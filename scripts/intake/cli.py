"""Orchestration and CLI entrypoint for consolidated Python recipe intake."""

from __future__ import annotations

import argparse
import logging
import os
from dataclasses import dataclass, field
from datetime import datetime, timezone
from pathlib import Path
from typing import Mapping, Protocol, Sequence
from urllib.parse import quote

from .db import (
    connect_motherduck,
    fetch_existing_slugs,
    insert_recipe_atomic,
)
from .images import audit_images_root, ingest_recipe_photos
from .parser import ParsedPhotoUpdate, load_trusted_emails, validate_and_parse_row
from .sheets_drive import (
    ADDED_HEADERS,
    ADDED_TAB,
    DEFAULT_FORM_TAB,
    FORM_HEADERS,
    SKIPPED_HEADERS,
    SKIPPED_TAB,
    GoogleWorkspaceClient,
    SheetRow,
)

logger = logging.getLogger(__name__)


def _redact_secret(message: str, secret: str) -> str:
    """Replace raw or URL-encoded occurrences of `secret` in error text."""
    if not secret:
        return message
    redacted = message.replace(secret, "<RECIPE_SHEET_ID>")
    encoded = quote(secret, safe="")
    if encoded != secret:
        redacted = redacted.replace(encoded, "<RECIPE_SHEET_ID>")
    return redacted


def _emit_warning(message: str) -> None:
    """Log a warning and emit a GitHub Actions annotation when running in CI."""
    logger.warning(message)
    if os.environ.get("GITHUB_ACTIONS", "").lower() == "true":
        escaped = (
            message.replace("%", "%25")
            .replace("\r", "%0D")
            .replace("\n", "%0A")
        )
        print(f"::warning::{escaped}")


def _write_github_outputs(
    summary: IntakeSummary, output_file: str | Path | None = None
) -> None:
    """Append intake result counters to `$GITHUB_OUTPUT` when available."""
    raw_target = (
        str(output_file)
        if output_file is not None
        else os.environ.get("GITHUB_OUTPUT", "")
    ).strip()
    if not raw_target:
        return
    lines = [
        f"added={len(summary.added)}",
        f"photos_added={len(summary.photos_added)}",
        f"photos_updated={len(summary.photos_updated)}",
        f"skipped={len(summary.skipped)}",
        f"warnings={len(summary.warnings)}",
        f"errors={len(summary.errors)}",
    ]
    with open(raw_target, "a", encoding="utf-8") as fh:
        fh.write("\n".join(lines) + "\n")


class IntakeWorkspaceClient(Protocol):
    """Protocol implemented by `GoogleWorkspaceClient` and test doubles."""

    def ensure_tab_with_headers(self, title: str, headers: Sequence[str]) -> None: ...
    def read_form_rows(self, tab_name: str = ...) -> list[SheetRow]: ...
    def read_logged_recipe_keys(self, tab_name: str = ...) -> set[tuple[str, str]]: ...
    def append_rows(self, tab_name: str, rows: Sequence[Sequence[str]]) -> None: ...
    def delete_rows_bottom_up(
        self, tab_name: str, row_numbers_1based: Sequence[int]
    ) -> None: ...
    def download_drive_file(self, file_id: str) -> bytes: ...


@dataclass
class IntakeSummary:
    """Counters and warnings produced by one intake run."""

    added: list[str] = field(default_factory=list)
    photos_added: list[str] = field(default_factory=list)
    photos_updated: list[str] = field(default_factory=list)
    skipped: list[tuple[str, str]] = field(default_factory=list)
    errors: list[str] = field(default_factory=list)
    warnings: list[str] = field(default_factory=list)
    deleted_rows: list[int] = field(default_factory=list)
    orphaned_image_dirs: list[Path] = field(default_factory=list)


def _log_added_row(
    *,
    workspace: IntakeWorkspaceClient,
    row_number: int,
    recipe_name: str,
    log_row: list[str],
    summary: IntakeSummary,
    rows_to_delete: list[int],
) -> None:
    try:
        workspace.append_rows(ADDED_TAB, [log_row])
    except Exception as exc:
        err_msg = (
            f"Failed to log row {row_number} ({recipe_name}) to '{ADDED_TAB}': "
            f"{type(exc).__name__}: {exc}"
        )
        logger.error(err_msg)
        summary.errors.append(err_msg)
        # Keep row in Form Responses so it is never deleted without an audit log entry.
        return
    rows_to_delete.append(row_number)


def _form_row_values(vals: Mapping[str, str]) -> list[str]:
    """Extract original Form Responses columns in canonical header order."""
    return [vals.get(col, "") for col in FORM_HEADERS]


def _process_photo_update_row(
    *,
    photo_update: ParsedPhotoUpdate,
    row_number: int,
    recipe_name: str,
    form_values: list[str],
    now_iso: str,
    dry_run: bool,
    workspace: IntakeWorkspaceClient,
    images_root: Path,
    summary: IntakeSummary,
    skipped_log_rows: list[list[str]],
    rows_to_delete: list[int],
) -> None:
    row_warnings: list[str] = [
        f"Ignored invalid photo ref '{ref}' for '{photo_update.slug}'."
        for ref in photo_update.invalid_photo_refs
    ]
    if photo_update.has_ignored_text_fields:
        row_warnings.append(
            f"Non-photo fields ignored in photo-only Update mode for '{photo_update.slug}'."
        )

    if dry_run:
        for warn in row_warnings:
            _emit_warning(warn)
            summary.warnings.append(warn)
        summary.photos_updated.append(photo_update.recipe)
        return

    saved_paths, photo_warnings = ingest_recipe_photos(
        photo_update.slug,
        photo_update.photo_file_ids,
        workspace.download_drive_file,
        images_root,
    )
    row_warnings.extend(photo_warnings)

    for warn in row_warnings:
        _emit_warning(warn)
        summary.warnings.append(warn)

    if not saved_paths:
        reason = (
            " | ".join(row_warnings)
            or "No valid photos saved in photo-only Update."
        )
        summary.skipped.append((recipe_name, reason))
        skipped_log_rows.append([now_iso, reason, *form_values])
        rows_to_delete.append(row_number)
        return

    summary.photos_updated.append(photo_update.recipe)
    _log_added_row(
        workspace=workspace,
        row_number=row_number,
        recipe_name=photo_update.recipe,
        log_row=[
            now_iso,
            photo_update.slug,
            " | ".join(["Photo-only Update", *row_warnings]),
            *form_values,
        ],
        summary=summary,
        rows_to_delete=rows_to_delete,
    )


def run_intake(
    *,
    workspace: IntakeWorkspaceClient,
    db_conn,
    images_root: Path,
    trusted_emails: set[str],
    form_tab: str = DEFAULT_FORM_TAB,
    dry_run: bool = False,
    summary: IntakeSummary | None = None,
) -> IntakeSummary:
    """Run one end-to-end Google Sheet -> MotherDuck + WebP intake pass."""
    if summary is None:
        summary = IntakeSummary()
    now_iso = datetime.now(timezone.utc).strftime("%Y-%m-%dT%H:%M:%SZ")

    existing_slugs = fetch_existing_slugs(db_conn)
    logged_added = workspace.read_logged_recipe_keys(ADDED_TAB)
    form_rows = workspace.read_form_rows(form_tab)

    if not dry_run and form_rows:
        workspace.ensure_tab_with_headers(ADDED_TAB, ADDED_HEADERS)
        workspace.ensure_tab_with_headers(SKIPPED_TAB, SKIPPED_HEADERS)

    skipped_log_rows: list[list[str]] = []
    rows_to_delete: list[int] = []

    for row in form_rows:
        vals = row.values
        ts = vals.get("Timestamp", "").strip()
        recipe_name = vals.get("Recipe Name", "").strip()
        form_values = _form_row_values(vals)

        if (ts, recipe_name) in logged_added and recipe_name:
            reason = "Already recorded in 'Added to DB' (cleaning up leftover Form row)."
            logger.info("Skipping row %s (%s): %s", row.row_number, recipe_name, reason)
            summary.skipped.append((recipe_name, reason))
            rows_to_delete.append(row.row_number)
            continue

        parsed_result = validate_and_parse_row(vals, trusted_emails, existing_slugs)
        if parsed_result.status == "parsed_photo_update" and parsed_result.photo_update is not None:
            _process_photo_update_row(
                photo_update=parsed_result.photo_update,
                row_number=row.row_number,
                recipe_name=recipe_name,
                form_values=form_values,
                now_iso=now_iso,
                dry_run=dry_run,
                workspace=workspace,
                images_root=images_root,
                summary=summary,
                skipped_log_rows=skipped_log_rows,
                rows_to_delete=rows_to_delete,
            )
            continue

        if parsed_result.status != "parsed" or parsed_result.recipe is None:
            logger.warning(
                "Skipping row %s (%s): %s",
                row.row_number,
                recipe_name or "<unnamed>",
                parsed_result.reason,
            )
            summary.skipped.append((recipe_name or "<unnamed>", parsed_result.reason))
            skipped_log_rows.append(
                [now_iso, parsed_result.reason, *form_values]
            )
            rows_to_delete.append(row.row_number)
            continue

        recipe = parsed_result.recipe
        row_warnings: list[str] = [
            f"Ignored invalid photo ref '{ref}' for '{recipe.slug}'."
            for ref in recipe.invalid_photo_refs
        ]

        if dry_run:
            for warn in row_warnings:
                _emit_warning(warn)
                summary.warnings.append(warn)
            summary.added.append(recipe.recipe)
            if recipe.photo_file_ids:
                summary.photos_added.append(recipe.recipe)
            existing_slugs.add(recipe.slug)
            continue

        try:
            insert_recipe_atomic(db_conn, recipe)
        except Exception as exc:
            err_msg = (
                f"DB insert failed for row {row.row_number} ({recipe.recipe}): "
                f"{type(exc).__name__}: {exc}"
            )
            logger.error(err_msg)
            summary.errors.append(err_msg)
            # Keep row in Form Responses so transient DB failures can be retried.
            continue

        if recipe.photo_file_ids:
            saved_paths, photo_warnings = ingest_recipe_photos(
                recipe.slug,
                recipe.photo_file_ids,
                workspace.download_drive_file,
                images_root,
            )
            row_warnings.extend(photo_warnings)
            if saved_paths:
                summary.photos_added.append(recipe.recipe)

        for warn in row_warnings:
            _emit_warning(warn)
            summary.warnings.append(warn)

        existing_slugs.add(recipe.slug)
        summary.added.append(recipe.recipe)
        _log_added_row(
            workspace=workspace,
            row_number=row.row_number,
            recipe_name=recipe.recipe,
            log_row=[
                now_iso,
                recipe.slug,
                " | ".join(row_warnings),
                *form_values,
            ],
            summary=summary,
            rows_to_delete=rows_to_delete,
        )

    if not dry_run:
        if skipped_log_rows:
            workspace.append_rows(SKIPPED_TAB, skipped_log_rows)
        if rows_to_delete:
            workspace.delete_rows_bottom_up(form_tab, rows_to_delete)
            summary.deleted_rows = sorted(set(rows_to_delete), reverse=True)

    audit = audit_images_root(images_root, existing_slugs)
    summary.orphaned_image_dirs = audit.orphaned_dirs

    audit_groups = (
        (
            audit.orphaned_dirs,
            "Orphaned image directory not in MotherDuck (kept for manual cleanup)",
        ),
        (
            audit.loose_files,
            "Loose file directly in images root (expected <slug>/<n>.webp)",
        ),
        (
            audit.empty_dirs,
            "Empty recipe image directory (no images found)",
        ),
        (
            audit.non_conforming_entries,
            "Non-conforming entry inside recipe image directory (expected <n>.webp)",
        ),
    )
    for paths, prefix in audit_groups:
        for path in paths:
            warn = f"{prefix}: {path}"
            _emit_warning(warn)
            summary.warnings.append(warn)

    return summary


def main(argv: Sequence[str] | None = None) -> int:
    """CLI entrypoint for scheduled or manual recipe intake runs."""
    parser = argparse.ArgumentParser(
        description="Ingest new recipe submissions from Google Sheets into MotherDuck + WebP."
    )
    parser.add_argument(
        "--sheet-id",
        default=os.environ.get("RECIPE_SHEET_ID", "").strip(),
        help="Google Spreadsheet ID (defaults to RECIPE_SHEET_ID env var).",
    )
    parser.add_argument(
        "--form-tab",
        default=os.environ.get("RECIPE_FORM_TAB", DEFAULT_FORM_TAB),
        help="Name of the Form Responses sheet tab.",
    )
    parser.add_argument(
        "--db",
        default=os.environ.get("MOTHERDUCK_DB", "md:recipes"),
        help="MotherDuck database URI (default: md:recipes).",
    )
    parser.add_argument(
        "--images-root",
        type=Path,
        default=Path("public/images"),
        help="Output root for per-slug WebP folders (default: public/images).",
    )
    parser.add_argument(
        "--dry-run",
        action="store_true",
        help="Validate and report without writing to MotherDuck, Sheets, or disk.",
    )
    args = parser.parse_args(argv)

    logging.basicConfig(
        level=logging.INFO,
        format="%(levelname)s %(message)s",
    )

    if not args.sheet_id:
        parser.error("Provide --sheet-id or set RECIPE_SHEET_ID.")

    trusted_emails = load_trusted_emails()
    if not trusted_emails:
        logger.warning("TRUSTED_SUBMITTER_EMAILS is empty; all rows will be skipped.")

    workspace = GoogleWorkspaceClient(args.sheet_id)
    db_conn = connect_motherduck(args.db)
    summary = IntakeSummary()
    try:
        run_intake(
            workspace=workspace,
            db_conn=db_conn,
            images_root=args.images_root,
            trusted_emails=trusted_emails,
            form_tab=args.form_tab,
            dry_run=args.dry_run,
            summary=summary,
        )
    except Exception as exc:
        err_msg = (
            f"Intake aborted ({type(exc).__name__}): "
            f"{_redact_secret(str(exc), args.sheet_id)}"
        )
        logger.error(err_msg)
        summary.errors.append(err_msg)
        return 1
    finally:
        db_conn.close()
        _write_github_outputs(summary)

    logger.info(
        "Intake complete: added=%d photos_added=%d photos_updated=%d skipped=%d warnings=%d errors=%d",
        len(summary.added),
        len(summary.photos_added),
        len(summary.photos_updated),
        len(summary.skipped),
        len(summary.warnings),
        len(summary.errors),
    )
    return 1 if summary.errors else 0
