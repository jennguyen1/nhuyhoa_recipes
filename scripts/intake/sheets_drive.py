"""Google Sheets & Google Drive API client for recipe intake."""

from __future__ import annotations

import io
import json
import os
from dataclasses import dataclass
from typing import Sequence

from .images import MAX_IMAGE_BYTES

DEFAULT_FORM_TAB = "Form Responses 1"
ADDED_TAB = "Added to DB"
SKIPPED_TAB = "Skipped / Errors"

FORM_HEADERS = [
    "Timestamp",
    "Email Address",
    "New or Update",
    "Recipe Name",
    "Recipe Type",
    "Recipe Tags",
    "Photo(s)",
    "Ingredients - Meat",
    "Ingredients - Veggie",
    "Ingredients - Fruit",
    "Ingredients - Other",
    "Instructions",
]
ADDED_HEADERS = ["Added At", "Slug", "Warnings", *FORM_HEADERS]
SKIPPED_HEADERS = ["Logged At", "Reason", *FORM_HEADERS]

SCOPES = (
    "https://www.googleapis.com/auth/spreadsheets",
    "https://www.googleapis.com/auth/drive.readonly",
)


def _quote_tab(tab_name: str) -> str:
    """Wrap a Google Sheets tab title in single quotes for A1 notation."""
    return "'" + tab_name.replace("'", "''") + "'"


@dataclass(frozen=True)
class SheetRow:
    """One data row from the Form Responses sheet with its 1-based sheet row index."""

    row_number: int
    values: dict[str, str]


def load_google_credentials():
    """Build service-account credentials from `GOOGLE_SERVICE_ACCOUNT_JSON` or file path."""
    from google.oauth2 import service_account

    raw_json = os.environ.get("GOOGLE_SERVICE_ACCOUNT_JSON", "").strip()
    if raw_json:
        info = json.loads(raw_json)
        return service_account.Credentials.from_service_account_info(
            info, scopes=SCOPES
        )

    sa_file = os.environ.get("GOOGLE_SERVICE_ACCOUNT_FILE", "").strip()
    if sa_file:
        return service_account.Credentials.from_service_account_file(
            sa_file, scopes=SCOPES
        )

    raise RuntimeError(
        "Missing Google credentials: set GOOGLE_SERVICE_ACCOUNT_JSON or GOOGLE_SERVICE_ACCOUNT_FILE."
    )


class GoogleWorkspaceClient:
    """Wrapper over Google Sheets v4 and Drive v3 APIs."""

    def __init__(self, spreadsheet_id: str, credentials=None) -> None:
        from googleapiclient.discovery import build

        creds = credentials or load_google_credentials()
        self.spreadsheet_id = spreadsheet_id
        self._sheets = build("sheets", "v4", credentials=creds, cache_discovery=False)
        self._drive = build("drive", "v3", credentials=creds, cache_discovery=False)
        self._sheet_ids_cache: dict[str, int] | None = None

    def _get_sheet_ids(self) -> dict[str, int]:
        if self._sheet_ids_cache is None:
            meta = (
                self._sheets.spreadsheets()
                .get(spreadsheetId=self.spreadsheet_id)
                .execute()
            )
            self._sheet_ids_cache = {
                s["properties"]["title"]: int(s["properties"]["sheetId"])
                for s in meta.get("sheets", [])
            }
        return self._sheet_ids_cache

    def ensure_tab_with_headers(self, title: str, headers: Sequence[str]) -> None:
        """Create tab if missing and write header row if row 1 is empty."""
        sheet_ids = self._get_sheet_ids()
        if title not in sheet_ids:
            self._sheets.spreadsheets().batchUpdate(
                spreadsheetId=self.spreadsheet_id,
                body={"requests": [{"addSheet": {"properties": {"title": title}}}]},
            ).execute()
            self._sheet_ids_cache = None

        existing = (
            self._sheets.spreadsheets()
            .values()
            .get(spreadsheetId=self.spreadsheet_id, range=f"{_quote_tab(title)}!1:1")
            .execute()
            .get("values", [])
        )
        if not existing:
            self._sheets.spreadsheets().values().update(
                spreadsheetId=self.spreadsheet_id,
                range=f"{_quote_tab(title)}!A1",
                valueInputOption="RAW",
                body={"values": [list(headers)]},
            ).execute()

    def read_form_rows(self, tab_name: str = DEFAULT_FORM_TAB) -> list[SheetRow]:
        """Read all non-empty data rows from the Form Responses tab."""
        raw_values = (
            self._sheets.spreadsheets()
            .values()
            .get(spreadsheetId=self.spreadsheet_id, range=_quote_tab(tab_name))
            .execute()
            .get("values", [])
        )
        if len(raw_values) <= 1:
            return []

        headers = [str(h).strip() for h in raw_values[0]]
        rows: list[SheetRow] = []
        for row_idx, raw_row in enumerate(raw_values[1:], start=2):
            if not any(str(cell).strip() for cell in raw_row):
                continue
            mapped = {
                header: str(raw_row[col_i]) if col_i < len(raw_row) else ""
                for col_i, header in enumerate(headers)
                if header
            }
            rows.append(SheetRow(row_number=row_idx, values=mapped))
        return rows

    def read_logged_recipe_keys(self, tab_name: str = ADDED_TAB) -> set[tuple[str, str]]:
        """Read `(Timestamp, Recipe Name)` pairs already recorded in `"Added to DB"`."""
        if tab_name not in self._get_sheet_ids():
            return set()
        raw_values = (
            self._sheets.spreadsheets()
            .values()
            .get(spreadsheetId=self.spreadsheet_id, range=_quote_tab(tab_name))
            .execute()
            .get("values", [])
        )
        if len(raw_values) <= 1:
            return set()

        headers = [str(h).strip() for h in raw_values[0]]
        try:
            name_col = headers.index("Recipe Name")
        except ValueError:
            return set()
        ts_col = headers.index("Timestamp") if "Timestamp" in headers else None

        keys: set[tuple[str, str]] = set()
        for row in raw_values[1:]:
            name = str(row[name_col]).strip() if name_col < len(row) else ""
            ts = (
                str(row[ts_col]).strip()
                if ts_col is not None and ts_col < len(row)
                else ""
            )
            if name:
                keys.add((ts, name))
        return keys

    def append_rows(self, tab_name: str, rows: Sequence[Sequence[str]]) -> None:
        """Append rows to a log tab using RAW values for formula safety."""
        if not rows:
            return
        self._sheets.spreadsheets().values().append(
            spreadsheetId=self.spreadsheet_id,
            range=f"{_quote_tab(tab_name)}!A1",
            valueInputOption="RAW",
            insertDataOption="INSERT_ROWS",
            body={"values": [list(r) for r in rows]},
        ).execute()

    def delete_rows_bottom_up(
        self, tab_name: str, row_numbers_1based: Sequence[int]
    ) -> None:
        """Delete processed rows from Form Responses bottom-up so indices do not shift."""
        if not row_numbers_1based:
            return
        sheet_id = self._get_sheet_ids()[tab_name]
        requests = [
            {
                "deleteDimension": {
                    "range": {
                        "sheetId": sheet_id,
                        "dimension": "ROWS",
                        "startIndex": row_num - 1,
                        "endIndex": row_num,
                    }
                }
            }
            for row_num in sorted(set(row_numbers_1based), reverse=True)
            if row_num >= 2
        ]
        if requests:
            self._sheets.spreadsheets().batchUpdate(
                spreadsheetId=self.spreadsheet_id,
                body={"requests": requests},
            ).execute()

    def download_drive_file(
        self, file_id: str, *, max_bytes: int = MAX_IMAGE_BYTES
    ) -> bytes:
        """Validate Drive metadata and stream up to `max_bytes` from Google Drive."""
        from googleapiclient.http import MediaIoBaseDownload

        meta = (
            self._drive.files()
            .get(
                fileId=file_id,
                fields="size,mimeType,name",
                supportsAllDrives=True,
            )
            .execute()
        )
        mime_type = str(meta.get("mimeType") or "").strip().lower()
        if (
            mime_type
            and not mime_type.startswith("image/")
            and mime_type != "application/octet-stream"
        ):
            raise ValueError(
                f"Drive file '{file_id}' has unsupported mimeType {mime_type!r}."
            )

        raw_size = meta.get("size")
        if raw_size:
            size_bytes = int(raw_size)
            if size_bytes > max_bytes:
                raise ValueError(
                    f"Drive file '{file_id}' exceeds max allowed size ({size_bytes} > {max_bytes} bytes)."
                )

        request = self._drive.files().get_media(
            fileId=file_id, supportsAllDrives=True
        )
        buffer = io.BytesIO()
        chunk_size = max(1, min(max_bytes, 1024 * 1024))
        downloader = MediaIoBaseDownload(buffer, request, chunksize=chunk_size)
        done = False
        while not done:
            _, done = downloader.next_chunk()
            if buffer.tell() > max_bytes:
                raise ValueError(
                    f"Drive file '{file_id}' exceeds max allowed size (>{max_bytes} bytes)."
                )
        return buffer.getvalue()
