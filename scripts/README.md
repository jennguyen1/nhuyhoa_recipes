# Recipe Intake Scripts

## 1. Overview & Purpose

`scripts/intake` ingests new Google Form recipe submissions from Google Sheets into MotherDuck (`md:recipes`) and converts linked Google Drive photos into EXIF-stripped WebP assets under `public/images/<slug>/`.

In manual terms, the workflow behaves like an inbox processor:
1. **Inputs:** Reads pending rows from the `Form Responses 1` tab (12 expected columns) and fetches any referenced photos from Google Drive.
2. **Checks & Transformations:** Filters submissions by a trusted `Email Address` allowlist, accepts `New` entries only, generates a canonical URL/folder slug (`slugify_recipe_title`), skips slugs that already exist in MotherDuck, normalizes tags/ingredients/instructions (stripping pasted `- ` / `* ` / `1. ` prefixes), and converts valid photos to resized `.webp` images (`1600px` max long edge, quality `82`) with EXIF/GPS metadata removed.
3. **Outputs:** Inserts each valid recipe atomically across 4 MotherDuck tables (`recipes`, `tags`, `ingredients`, `instructions`), writes `.webp` files to `public/images/<slug>/1.webp`, `2.webp`, ..., and appends audit entries to `"Added to DB"` or `"Skipped / Errors"`.
4. **Post-Processing & Manual Steps:** Deletes processed rows bottom-up from `Form Responses 1` after logging, flags missing/corrupt photos as warnings without blocking the recipe, audits `public/images/` for orphaned `<slug>/` folders, loose files, empty folders, and non-`<n>.webp` entries (kept for manual cleanup, emitting `::warning::` annotations in GitHub Actions), and leaves `youtube` empty (`""`) for manual entry in MotherDuck.

---

## 2. Quick Start

1. **Create `.venv` and install dependencies** (from the repo root):
   ```powershell
   python -m venv .venv
   .\.venv\Scripts\python.exe -m pip install -r requirements.txt
   ```
2. **Set required environment variables:**
   ```powershell
   $env:MOTHERDUCK_TOKEN = "<your-motherduck-token>"
   $env:GOOGLE_SERVICE_ACCOUNT_FILE = "<path-to-service-account.json>"
   $env:TRUSTED_SUBMITTER_EMAILS = "you@example.com"
   $env:RECIPE_SHEET_ID = "<google-spreadsheet-id>"
   ```
3. **Validate with `--dry-run`, then run live:**
   ```powershell
   .\.venv\Scripts\python.exe -m scripts.intake --dry-run
   .\.venv\Scripts\python.exe -m scripts.intake
   ```

---

## 3. Prerequisites & Installation

- **Runtime:** Python virtual environment (`.venv`; tested locally on Python `3.14.11`).
- **Dependencies** ([../requirements.txt](../requirements.txt)):
  - `duckdb>=1.1.0`
  - `google-api-python-client>=2.150.0`
  - `google-auth>=2.35.0`
  - `pillow>=11.0.0`
  - `pillow-heif>=0.20.0` (HEIC/iPhone image support)
- **Permissions:**
  - **MotherDuck:** Write access to `md:recipes` (`recipes`, `tags`, `ingredients`, `instructions`).
  - **Google Service Account:** Shared with the recipe Spreadsheet (editor access to create/append `"Added to DB"` and `"Skipped / Errors"` and delete processed rows from `Form Responses 1`) and the Drive upload folder (`drive.readonly` scope).
- **Expected Sheet Headers (`Form Responses 1`):**
  `Timestamp`, `Email Address`, `New or Update`, `Recipe Name`, `Recipe Type`, `Recipe Tags`, `Photo(s)`, `Ingredients - Meat`, `Ingredients - Veggie`, `Ingredients - Fruit`, `Ingredients - Other`, `Instructions`.

---

## 4. Usage & Examples

**Dry run (happy path first — validates rows without writing to MotherDuck, Sheets, or disk):**
```powershell
.\.venv\Scripts\python.exe -m scripts.intake --dry-run
```

**Default live run (uses environment variables and default tab/DB/output paths):**
```powershell
.\.venv\Scripts\python.exe -m scripts.intake
```

**Override Spreadsheet ID, tab name, database, or image output directory:**
```powershell
.\.venv\Scripts\python.exe -m scripts.intake `
  --sheet-id "<google-spreadsheet-id>" `
  --form-tab "Form Responses 1" `
  --db "md:recipes" `
  --images-root "public/images"
```

**Linux / GitHub Actions:**
```bash
python -m scripts.intake
```

**Run unit tests (uses in-memory DBs and mock Sheets/Drive):**
```powershell
.\.venv\Scripts\python.exe -m unittest discover -s tests/intake -v
```

---

## 5. Configuration & CLI Reference

### CLI Flags (`python -m scripts.intake`)

| Flag | Required | Default | Behavior |
| :--- | :--- | :--- | :--- |
| `--sheet-id` | Yes (unless `RECIPE_SHEET_ID` is set) | `$RECIPE_SHEET_ID` | Google Spreadsheet ID to read/update. Exits with code `2` if missing. |
| `--form-tab` | No | `$RECIPE_FORM_TAB` or `"Form Responses 1"` | Source tab containing Form submissions. |
| `--db` | No | `$MOTHERDUCK_DB` or `"md:recipes"` | MotherDuck/DuckDB target URI. |
| `--images-root` | No | `public/images` | Root directory for `<slug>/<n>.webp` outputs and orphan checks. |
| `--dry-run` | No | `False` | Parses and validates rows (and audits `public/images/`) without DB, Sheet, or file writes. |
| `-h`, `--help` | No | — | Prints CLI usage and exits `0`. |

### Environment Variables

| Variable | Required | Default | Behavior |
| :--- | :--- | :--- | :--- |
| `MOTHERDUCK_TOKEN` | Yes (live/dry-run DB read) | `$motherduck_token` fallback | Passed via DuckDB `config` (never URI string). Raises `RuntimeError` if missing. |
| `GOOGLE_SERVICE_ACCOUNT_JSON` | Yes (unless `_FILE` is set) | `""` | Raw service-account JSON string (preferred for GitHub Actions Secrets). |
| `GOOGLE_SERVICE_ACCOUNT_FILE` | Yes (unless `_JSON` is set) | `""` | Path to local service-account JSON key file (checked if `_JSON` is empty). |
| `TRUSTED_SUBMITTER_EMAILS` | Yes (otherwise all rows skip) | `""` | Comma/semicolon/newline-separated allowlist of trusted `Email Address` values. |
| `RECIPE_SHEET_ID` | Yes (unless `--sheet-id` is set) | `""` | Fallback Spreadsheet ID when `--sheet-id` is omitted. |
| `RECIPE_FORM_TAB` | No | `"Form Responses 1"` | Fallback Form Responses tab name. |
| `MOTHERDUCK_DB` | No | `"md:recipes"` | Fallback MotherDuck database URI. |

### Exit Codes

| Exit Code | Meaning |
| :--- | :--- |
| `0` | Intake completed with zero DB insert failures (skipped rows and photo/orphan warnings still return `0`). |
| `1` | One or more recipes failed during `insert_recipe_atomic`. |
| `2` | `argparse` failure (e.g., neither `--sheet-id` nor `RECIPE_SHEET_ID` provided). |
| Non-zero traceback | Missing/invalid `MOTHERDUCK_TOKEN` or Google credentials (`RuntimeError`). |

---

## 6. Errors, Edge Cases & Recovery

- **Missing `TRUSTED_SUBMITTER_EMAILS`:** Logs a warning and skips every row as `skip_invalid_email` into `"Skipped / Errors"`. Set the allowlist and re-submit or restore rows to re-process.
- **Row skipped (`Duplicate Slug`, `Update Not Supported`, `Invalid Email`, `Invalid Recipe`):** Logged to `"Skipped / Errors"` with timestamp and reason, then deleted from `Form Responses 1`. To retry after fixing data, delete the entry from `"Skipped / Errors"` (if re-entered in `Form Responses 1`) or submit a fresh Form entry.
- **Database insert failure (`exit 1`):** `insert_recipe_atomic` rolls back the 4-table transaction (`BEGIN`/`ROLLBACK`) and **leaves the row in `Form Responses 1`** so the next run retries it cleanly.
- **Photo download, decode, or ref error:** Logs a warning to output and `"Added to DB"` (`Warnings` column), skips only the bad photo, and **still ingests the recipe** (enforce limits: `<= 25 MiB` raw payload, `<= 40,000,000` pixels). Add missing `.webp` photos manually under `public/images/<slug>/` if needed.
- **Unlinked or non-conforming `public/images/` assets:** `audit_images_root()` warns on orphaned `<slug>/` folders not in MotherDuck, loose files directly under `public/images/`, empty `<slug>/` folders, and entries inside `<slug>/` not matching `<n>.webp` (emitting `::warning::` annotations when `GITHUB_ACTIONS=true`). Assets are **not** auto-deleted and should be cleaned up manually.
- **Google Sheets formula safety:** Log appends use `valueInputOption="RAW"` so user-supplied values starting with `=`, `+`, `-`, or `@` are stored literally.

---

## 7. References

- Entrypoint & CLI: [intake/__main__.py](intake/__main__.py), [intake/cli.py](intake/cli.py)
- Parsing & Slugification: [intake/parser.py](intake/parser.py), [intake/slugify.py](intake/slugify.py)
- Persistence & Images: [intake/db.py](intake/db.py), [intake/images.py](intake/images.py), [intake/sheets_drive.py](intake/sheets_drive.py)
- Astro Slug Parity: [../src/lib/recipes.ts](../src/lib/recipes.ts) (`slugifyRecipeTitle`)
- Dependencies & Tests: [../requirements.txt](../requirements.txt), [../tests/intake/](../tests/intake/)
- Architecture Decisions: [../DECISIONS.md](../DECISIONS.md) (`DEC-009`, `DEC-010`, `DEC-011`)
