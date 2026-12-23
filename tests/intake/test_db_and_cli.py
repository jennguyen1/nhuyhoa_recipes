"""Tests for DB atomic inserts, duplicate checks, and end-to-end intake flow."""

import contextlib
import io
import os
import sqlite3
import tempfile
import unittest
from pathlib import Path
from unittest import mock

import duckdb
from PIL import Image

from scripts.intake.add_photo import main as add_photo_main
from scripts.intake.cli import IntakeSummary, _write_github_outputs, main as intake_main, run_intake
from scripts.intake.db import (
    fetch_existing_slugs,
    insert_recipe_atomic,
)


def _recipe_exists(conn, recipe_name: str) -> bool:
    row = conn.execute(
        "SELECT COUNT(*) FROM recipes WHERE recipe = ?",
        [recipe_name],
    ).fetchone()
    return bool(row and int(row[0]) > 0)
from scripts.intake.parser import ParsedRecipe
from scripts.intake.sheets_drive import (
    ADDED_TAB,
    SKIPPED_TAB,
    GoogleWorkspaceClient,
    SheetRow,
)


def _create_test_db() -> sqlite3.Connection:
    conn = sqlite3.connect(":memory:", isolation_level=None)
    conn.execute(
        "CREATE TABLE recipes (recipe TEXT PRIMARY KEY, meal_type TEXT NOT NULL, youtube TEXT)"
    )
    conn.execute("CREATE TABLE tags (recipe TEXT NOT NULL, tag TEXT NOT NULL)")
    conn.execute(
        "CREATE TABLE ingredients (recipe TEXT NOT NULL, i_type TEXT NOT NULL, ingredients TEXT NOT NULL)"
    )
    conn.execute(
        "CREATE TABLE instructions (recipe TEXT NOT NULL, idx INTEGER NOT NULL, instructions TEXT NOT NULL)"
    )
    return conn


class FakeWorkspace:
    def __init__(self, rows: list[SheetRow], files: dict[str, bytes] | None = None) -> None:
        self.rows = rows
        self.files = files or {}
        self.appended: dict[str, list[list[str]]] = {}
        self.deleted_rows: list[int] = []
        self.ensured_tabs: list[str] = []

    def ensure_tab_with_headers(self, title: str, headers) -> None:
        self.ensured_tabs.append(title)

    def read_form_rows(self, tab_name: str = "Form Responses 1") -> list[SheetRow]:
        return list(self.rows)

    def read_logged_recipe_keys(self, tab_name: str = ADDED_TAB) -> set[tuple[str, str]]:
        return set()

    def append_rows(self, tab_name: str, rows) -> None:
        self.appended.setdefault(tab_name, []).extend(list(r) for r in rows)

    def delete_rows_bottom_up(self, tab_name: str, row_numbers_1based) -> None:
        self.deleted_rows = sorted(set(row_numbers_1based), reverse=True)

    def download_drive_file(self, file_id: str) -> bytes:
        if file_id not in self.files:
            raise RuntimeError(f"Simulated Drive download failure for {file_id}")
        return self.files[file_id]


class DbAndCliTests(unittest.TestCase):
    def test_recipe_exists_handles_apostrophes_and_atomic_rollback(self) -> None:
        conn = _create_test_db()
        try:
            recipe = ParsedRecipe(
                timestamp="2026-12-19",
                recipe="Mom's Phở",
                slug="moms-pho",
                meal_type="dinner",
                youtube="",
                tags=("vietnamese",),
                ingredients=(("meat", "beef"),),
                instructions=("Simmer.",),
                photo_file_ids=(),
            )
            insert_recipe_atomic(conn, recipe)
            self.assertTrue(_recipe_exists(conn, "Mom's Phở"))
            self.assertEqual(fetch_existing_slugs(conn), {"moms-pho"})

            # Force a failure inside the 4-table transaction (NULL instruction violates NOT NULL)
            bad_recipe = ParsedRecipe(
                timestamp="2026-12-19",
                recipe="Broken Recipe",
                slug="broken-recipe",
                meal_type="lunch",
                youtube="",
                tags=("soup",),
                ingredients=(("other", "salt"),),
                instructions=(None,),  # type: ignore[arg-type]
                photo_file_ids=(),
            )
            with self.assertRaises(sqlite3.IntegrityError):
                insert_recipe_atomic(conn, bad_recipe)

            self.assertFalse(_recipe_exists(conn, "Broken Recipe"))
            tag_rows = conn.execute(
                "SELECT COUNT(*) FROM tags WHERE recipe = ?", ["Broken Recipe"]
            ).fetchone()[0]
            self.assertEqual(tag_rows, 0)
        finally:
            conn.close()

    def test_run_intake_end_to_end_and_photo_warning_keeps_recipe(self) -> None:
        conn = _create_test_db()
        try:
            conn.execute(
                "INSERT INTO recipes (recipe, meal_type, youtube) VALUES (?, ?, ?)",
                ["Phở Bò", "dinner", ""],
            )
            rows = [
                SheetRow(
                    row_number=2,
                    values={
                        "Timestamp": "t1",
                        "Email Address": "cook@example.com",
                        "New or Update": "New",
                        "Recipe Name": "Pho Bo",  # collides on slug pho-bo
                        "Recipe Type": "Dinner",
                        "Recipe Tags": "",
                        "Photo(s)": "",
                        "Ingredients - Meat": "",
                        "Ingredients - Veggie": "",
                        "Ingredients - Fruit": "",
                        "Ingredients - Other": "",
                        "Instructions": "",
                    },
                ),
                SheetRow(
                    row_number=3,
                    values={
                        "Timestamp": "t2",
                        "Email Address": "bad@example.com",
                        "New or Update": "New",
                        "Recipe Name": "Untrusted Dish",
                        "Recipe Type": "Lunch",
                        "Recipe Tags": "",
                        "Photo(s)": "",
                        "Ingredients - Meat": "",
                        "Ingredients - Veggie": "",
                        "Ingredients - Fruit": "",
                        "Ingredients - Other": "",
                        "Instructions": "",
                    },
                ),
                SheetRow(
                    row_number=4,
                    values={
                        "Timestamp": "t3",
                        "Email Address": "cook@example.com",
                        "New or Update": "Update",
                        "Recipe Name": "Phở Bò",
                        "Recipe Type": "Dinner",
                        "Recipe Tags": "",
                        "Photo(s)": "",
                        "Ingredients - Meat": "",
                        "Ingredients - Veggie": "",
                        "Ingredients - Fruit": "",
                        "Ingredients - Other": "",
                        "Instructions": "",
                    },
                ),
                SheetRow(
                    row_number=5,
                    values={
                        "Timestamp": "t4",
                        "Email Address": "cook@example.com",
                        "New or Update": "New",
                        "Recipe Name": "Cơm Tấm",
                        "Recipe Type": "Dinner",
                        "Recipe Tags": "Vietnamese",
                        "Photo(s)": "https://drive.google.com/open?id=MISSING_FILE_ID_123",
                        "Ingredients - Meat": "pork chop",
                        "Ingredients - Veggie": "",
                        "Ingredients - Fruit": "",
                        "Ingredients - Other": "broken rice",
                        "Instructions": "1. Grill pork.",
                    },
                ),
            ]
            workspace = FakeWorkspace(rows)
            with tempfile.TemporaryDirectory() as tmp:
                images_root = Path(tmp)
                (images_root / "stale-orphan").mkdir()

                summary = run_intake(
                    workspace=workspace,
                    db_conn=conn,
                    images_root=images_root,
                    trusted_emails={"cook@example.com"},
                    dry_run=False,
                )

                self.assertEqual(summary.added, ["Cơm Tấm"])
                self.assertEqual(len(summary.skipped), 3)
                self.assertEqual(summary.errors, [])
                self.assertTrue(_recipe_exists(conn, "Cơm Tấm"))
                self.assertEqual(workspace.deleted_rows, [5, 4, 3, 2])
                self.assertEqual(len(workspace.appended[ADDED_TAB]), 1)
                self.assertEqual(len(workspace.appended[SKIPPED_TAB]), 3)
                self.assertTrue(
                    any("MISSING_FILE_ID_123" in w for w in summary.warnings)
                )
                self.assertEqual(
                    [p.name for p in summary.orphaned_image_dirs],
                    ["stale-orphan"],
                )
        finally:
            conn.close()

    def test_dry_run_makes_no_changes(self) -> None:
        conn = _create_test_db()
        try:
            workspace = FakeWorkspace(
                [
                    SheetRow(
                        row_number=2,
                        values={
                            "Timestamp": "t1",
                            "Email Address": "cook@example.com",
                            "New or Update": "New",
                            "Recipe Name": "Bánh Mì",
                            "Recipe Type": "Lunch",
                            "Recipe Tags": "Vietnamese",
                            "Photo(s)": "",
                            "Ingredients - Meat": "pate",
                            "Ingredients - Veggie": "",
                            "Ingredients - Fruit": "",
                            "Ingredients - Other": "baguette",
                            "Instructions": "Assemble.",
                        },
                    )
                ]
            )
            with tempfile.TemporaryDirectory() as tmp:
                summary = run_intake(
                    workspace=workspace,
                    db_conn=conn,
                    images_root=Path(tmp),
                    trusted_emails={"cook@example.com"},
                    dry_run=True,
                )
                self.assertEqual(summary.added, ["Bánh Mì"])
                self.assertFalse(_recipe_exists(conn, "Bánh Mì"))
                self.assertEqual(workspace.appended, {})
                self.assertEqual(workspace.deleted_rows, [])
        finally:
            conn.close()

    def test_duckdb_atomic_insert_and_rollback(self) -> None:
        conn = duckdb.connect(":memory:")
        try:
            conn.execute(
                "CREATE TABLE recipes (recipe VARCHAR PRIMARY KEY, meal_type VARCHAR NOT NULL, youtube VARCHAR)"
            )
            conn.execute(
                "CREATE TABLE tags (recipe VARCHAR NOT NULL, tag VARCHAR NOT NULL)"
            )
            conn.execute(
                "CREATE TABLE ingredients (recipe VARCHAR NOT NULL, i_type VARCHAR NOT NULL, ingredients VARCHAR NOT NULL)"
            )
            conn.execute(
                "CREATE TABLE instructions (recipe VARCHAR NOT NULL, idx INTEGER NOT NULL, instructions VARCHAR NOT NULL)"
            )

            good = ParsedRecipe(
                timestamp="2026-12-19",
                recipe="Mom's Phở",
                slug="moms-pho",
                meal_type="dinner",
                youtube="",
                tags=("vietnamese",),
                ingredients=(("meat", "beef"),),
                instructions=("Simmer.",),
                photo_file_ids=(),
            )
            insert_recipe_atomic(conn, good)
            self.assertTrue(_recipe_exists(conn, "Mom's Phở"))
            self.assertEqual(fetch_existing_slugs(conn), {"moms-pho"})

            broken = ParsedRecipe(
                timestamp="2026-12-19",
                recipe="Broken DuckDB Recipe",
                slug="broken-duckdb-recipe",
                meal_type="lunch",
                youtube="",
                tags=("soup",),
                ingredients=(("other", "salt"),),
                instructions=(None,),  # type: ignore[arg-type]
                photo_file_ids=(),
            )
            with self.assertRaises(duckdb.ConstraintException):
                insert_recipe_atomic(conn, broken)

            self.assertFalse(_recipe_exists(conn, "Broken DuckDB Recipe"))
            tag_count = conn.execute(
                "SELECT COUNT(*) FROM tags WHERE recipe = ?", ["Broken DuckDB Recipe"]
            ).fetchone()[0]
            self.assertEqual(tag_count, 0)
        finally:
            conn.close()

    def test_run_intake_warns_on_image_audit_issues_and_emits_ci_annotations(self) -> None:
        conn = _create_test_db()
        try:
            conn.execute(
                "INSERT INTO recipes (recipe, meal_type, youtube) VALUES (?, ?, ?)",
                ["Phở Bò", "dinner", ""],
            )
            workspace = FakeWorkspace([])
            with tempfile.TemporaryDirectory() as tmp:
                images_root = Path(tmp)
                (images_root / "loose.webp").write_bytes(b"x")
                pho_dir = images_root / "pho-bo"
                pho_dir.mkdir()
                (pho_dir / "1.webp").write_bytes(b"ok")
                (pho_dir / "extra.png").write_bytes(b"bad")
                (images_root / "orphan-dish").mkdir()

                stdout = io.StringIO()
                with (
                    mock.patch.dict(os.environ, {"GITHUB_ACTIONS": "true"}),
                    contextlib.redirect_stdout(stdout),
                ):
                    summary = run_intake(
                        workspace=workspace,
                        db_conn=conn,
                        images_root=images_root,
                        trusted_emails=set(),
                        dry_run=True,
                    )

                self.assertEqual(len(summary.warnings), 3)
                out = stdout.getvalue()
                self.assertIn("::warning::Orphaned image directory", out)
                self.assertIn("::warning::Loose file directly in images root", out)
                self.assertIn("::warning::Non-conforming entry inside recipe image directory", out)
        finally:
            conn.close()

    def test_run_intake_photo_only_update_and_add_photo_cli(self) -> None:
        conn = _create_test_db()
        try:
            conn.execute(
                "INSERT INTO recipes (recipe, meal_type, youtube) VALUES (?, ?, ?)",
                ["Bánh Flan Cà Phê", "dessert", ""],
            )
            buf = io.BytesIO()
            Image.new("RGB", (300, 200), color=(200, 140, 80)).save(buf, format="JPEG")
            valid_jpeg = buf.getvalue()

            rows = [
                SheetRow(
                    row_number=2,
                    values={
                        "Timestamp": "t-update",
                        "Email Address": "cook@example.com",
                        "New or Update": "Update",
                        "Recipe Name": "Bánh Flan Cà Phê",
                        "Recipe Type": "",
                        "Recipe Tags": "",
                        "Photo(s)": "https://drive.google.com/open?id=PHOTO_ID_1234567890",
                        "Ingredients - Meat": "",
                        "Ingredients - Veggie": "",
                        "Ingredients - Fruit": "",
                        "Ingredients - Other": "",
                        "Instructions": "",
                    },
                )
            ]
            workspace = FakeWorkspace(
                rows,
                files={"PHOTO_ID_1234567890": valid_jpeg},
            )
            with tempfile.TemporaryDirectory() as tmp:
                images_root = Path(tmp) / "images"
                summary = run_intake(
                    workspace=workspace,
                    db_conn=conn,
                    images_root=images_root,
                    trusted_emails={"cook@example.com"},
                    dry_run=False,
                )

                self.assertEqual(summary.added, [])
                self.assertEqual(summary.photos_updated, ["Bánh Flan Cà Phê"])
                self.assertEqual(summary.skipped, [])
                self.assertEqual(summary.errors, [])
                self.assertEqual(workspace.deleted_rows, [2])
                self.assertEqual(
                    workspace.appended[ADDED_TAB][0][4],
                    "Photo-only Update",
                )
                first_photo = images_root / "banh-flan-ca-phe" / "1.webp"
                self.assertTrue(first_photo.exists())

                local_src = Path(tmp) / "extra.jpg"
                local_src.write_bytes(valid_jpeg)
                stdout = io.StringIO()
                with contextlib.redirect_stdout(stdout):
                    exit_code = add_photo_main(
                        [
                            "Bánh Flan Cà Phê",
                            str(local_src),
                            "--images-root",
                            str(images_root),
                        ]
                    )
                self.assertEqual(exit_code, 0)
                second_photo = images_root / "banh-flan-ca-phe" / "2.webp"
                self.assertTrue(second_photo.exists())
                self.assertIn("2.webp", stdout.getvalue())
        finally:
            conn.close()

    def test_google_workspace_client_raw_append_and_drive_size_mime_guards(self) -> None:
        client = GoogleWorkspaceClient.__new__(GoogleWorkspaceClient)
        append_calls: list[dict[str, object]] = []

        class _FakeValues:
            def append(self, **kwargs):
                append_calls.append(kwargs)
                return mock.Mock(execute=lambda: {})

        client._sheets = mock.Mock(
            spreadsheets=lambda: mock.Mock(values=lambda: _FakeValues())
        )
        client.spreadsheet_id = "sheet-123"
        client.append_rows(ADDED_TAB, [["2026-12-20", "=SUM(A1:A2)", "sum", "now", ""]])
        self.assertEqual(len(append_calls), 1)
        self.assertEqual(append_calls[0]["valueInputOption"], "RAW")

        def _make_drive_mock(meta: dict[str, object]):
            files_resource = mock.Mock()
            files_resource.get.return_value = mock.Mock(execute=lambda: meta)
            files_resource.get_media.return_value = mock.Mock()
            return mock.Mock(files=lambda: files_resource)

        # Reject unsupported non-image mimeType before downloading media
        client._drive = _make_drive_mock({"mimeType": "video/mp4", "size": "100"})
        with self.assertRaises(ValueError):
            client.download_drive_file("vid-1", max_bytes=1024)
        client._drive.files().get_media.assert_not_called()

        # Reject oversized Drive metadata before downloading media
        client._drive = _make_drive_mock({"mimeType": "image/jpeg", "size": "2048"})
        with self.assertRaises(ValueError):
            client.download_drive_file("big-1", max_bytes=1024)
        client._drive.files().get_media.assert_not_called()

        # Abort mid-stream if chunked bytes exceed max_bytes despite missing metadata size
        client._drive = _make_drive_mock({"mimeType": "application/octet-stream", "size": ""})
        seen_chunksizes: list[int | None] = []

        class _OversizeDownloader:
            def __init__(self, buf: io.BytesIO, _req, chunksize: int | None = None) -> None:
                self._buf = buf
                self._step = 0
                seen_chunksizes.append(chunksize)

            def next_chunk(self):
                self._step += 1
                self._buf.write(b"x" * 600)
                return None, self._step >= 2

        with mock.patch("googleapiclient.http.MediaIoBaseDownload", _OversizeDownloader):
            with self.assertRaises(ValueError):
                client.download_drive_file("stream-big", max_bytes=1024)
        self.assertEqual(seen_chunksizes, [1024])

        # Allow valid image payload within max_bytes
        client._drive = _make_drive_mock({"mimeType": "image/jpeg", "size": "12"})

        class _OkDownloader:
            def __init__(self, buf: io.BytesIO, _req, chunksize: int | None = None) -> None:
                self._buf = buf
                seen_chunksizes.append(chunksize)

            def next_chunk(self):
                self._buf.write(b"hello-pixels")
                return None, True

        with mock.patch("googleapiclient.http.MediaIoBaseDownload", _OkDownloader):
            self.assertEqual(
                client.download_drive_file("ok-1", max_bytes=1024),
                b"hello-pixels",
            )
        self.assertEqual(seen_chunksizes, [1024, 1024])

    def test_main_writes_github_output_counters(self) -> None:
        conn = _create_test_db()
        fake_workspace = FakeWorkspace(
            [
                SheetRow(
                    row_number=2,
                    values={
                        "Timestamp": "t1",
                        "Email Address": "cook@example.com",
                        "New or Update": "New",
                        "Recipe Name": "Bánh Cuốn",
                        "Recipe Type": "Breakfast",
                        "Recipe Tags": "Vietnamese",
                        "Photo(s)": "",
                        "Ingredients - Meat": "ground pork",
                        "Ingredients - Veggie": "",
                        "Ingredients - Fruit": "",
                        "Ingredients - Other": "rice batter",
                        "Instructions": "Steam.",
                    },
                )
            ]
        )
        with tempfile.TemporaryDirectory() as tmp:
            gh_output = Path(tmp) / "github_output.txt"
            images_root = Path(tmp) / "images"
            images_root.mkdir()
            with (
                mock.patch.dict(
                    os.environ,
                    {
                        "GITHUB_OUTPUT": str(gh_output),
                        "RECIPE_SHEET_ID": "sheet-123",
                        "TRUSTED_SUBMITTER_EMAILS": "cook@example.com",
                    },
                ),
                mock.patch("scripts.intake.cli.GoogleWorkspaceClient", return_value=fake_workspace),
                mock.patch("scripts.intake.cli.connect_motherduck", return_value=conn),
            ):
                exit_code = intake_main(["--images-root", str(images_root)])

            self.assertEqual(exit_code, 0)
            written = gh_output.read_text(encoding="utf-8").splitlines()
            self.assertEqual(
                written,
                [
                    "added=1",
                    "photos_updated=0",
                    "skipped=0",
                    "warnings=0",
                    "errors=0",
                ],
            )

        # Direct helper test for non-zero counters when GITHUB_OUTPUT is provided
        with tempfile.TemporaryDirectory() as tmp:
            gh_output = Path(tmp) / "out.txt"
            _write_github_outputs(
                IntakeSummary(
                    added=["A", "B"],
                    photos_updated=["C"],
                    skipped=[("D", "dup")],
                    warnings=["w1"],
                    errors=["e1"],
                ),
                output_file=gh_output,
            )
            self.assertEqual(
                gh_output.read_text(encoding="utf-8").splitlines(),
                [
                    "added=2",
                    "photos_updated=1",
                    "skipped=1",
                    "warnings=1",
                    "errors=1",
                ],
            )


if __name__ == "__main__":
    unittest.main()
