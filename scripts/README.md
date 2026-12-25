# Recipe Intake Scripts

## 1. Overview & Purpose

`scripts/intake` ingests new Google Form recipe submissions from Google Sheets into MotherDuck (`md:recipes`) and converts linked Google Drive photos into EXIF-stripped WebP assets under `public/images/<slug>/`.

In manual terms, the workflow behaves like an inbox processor:
1. **Inputs:** Reads pending rows from the `Form Responses 1` tab (12 expected columns) and fetches any referenced photos from Google Drive.
2. **Checks & Transformations:** Filters submissions by a trusted `Email Address` allowlist; for `New` entries, generates a canonical slug (`slugify_recipe_title`), skips duplicates already in MotherDuck, normalizes tags/ingredients/instructions (stripping pasted `- ` / `* ` / `1. ` prefixes; parsing optional `ingredient | amount unit` lines into `ingredients`, `amount`, and `unit`), and converts valid photos to resized `.webp` images (`1600px` max long edge, quality `82`) with EXIF/GPS metadata removed. For `Update` entries, verifies the recipe already exists in MotherDuck and appends `'Photo(s)'` as the next `<n>.webp` files without modifying MotherDuck text tables.
3. **Outputs:** Inserts each new recipe atomically across 4 MotherDuck tables (`recipes`, `tags`, `ingredients`, `instructions`), writes/appends `.webp` files to `public/images/<slug>/1.webp`, `2.webp`, ..., and appends audit entries with intake metadata first followed by all 12 original Form columns to `"Added to DB"` (`Added At`, `Slug`, `Warnings`, ...) or `"Skipped / Errors"` (`Logged At`, `Reason`, ...).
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
See [../.github/workflows/intake.yml](../.github/workflows/intake.yml) for the scheduled (`9 7 1,15 * *`, 1st and 15th of every month at `07:09 UTC`) and manual (`workflow_dispatch` with optional `dry_run` input) automation. Run live manual `workflow_dispatch` triggers from `main` (non-`main` branches fail fast unless `dry_run` is enabled); note that GitHub automatically disables scheduled workflows after 60 days of repository inactivity.

When `GITHUB_OUTPUT` is set, `python -m scripts.intake` appends `added`, `photos_added` (new recipes with saved photos), `photos_updated` (photo-only `Update` rows), `skipped`, `warnings`, and `errors` counts. Any new/updated `public/images/<slug>/` files are committed to `dev` and merged into `main`. Site rebuilds and deploys are handled independently by [../.github/workflows/deploy.yml](../.github/workflows/deploy.yml) on its own schedule (`9 7 3,17 * *`, 3rd and 17th of every month at `07:09 UTC`), on pushes to `dev`/`main`, or via manual `workflow_dispatch`.

**Add photos to an existing recipe via Google Form / Sheet (photo-only `Update`):**
1. Submit the Google Form with `New or Update` set to `Update`.
2. Enter the existing `Recipe Name` (must match an existing recipe in MotherDuck by canonical slug) and attach one or more Drive links in `Photo(s)`.
3. Leave `Recipe Type`, `Recipe Tags`, `Ingredients - *`, and `Instructions` blank (any non-photo fields entered in `Update` mode are ignored, and a warning is logged).
4. On the next `python -m scripts.intake` run, photos are converted and appended after the highest existing `<n>.webp` index under `public/images/<slug>/`, logged to `"Added to DB"` (`Photo-only Update`), and removed from `Form Responses 1`.

**Add, replace, or delete photos for an existing recipe on a local computer (`add_photo`):**
```powershell
# Append photos (accepts either a recipe slug or a full recipe title)
.\.venv\Scripts\python.exe -m scripts.intake.add_photo "banh-flan-ca-phe" path\to\photo1.jpg path\to\photo2.heic

# Replace a single slot (e.g. 2.webp) from an original, optionally rotating 90/180/270 deg CW
.\.venv\Scripts\python.exe -m scripts.intake.add_photo "banh-bao" path\to\original2.jpg --slot 2 --rotate 90

# Replace all existing <n>.webp files for a recipe (prunes trailing slots if fewer photos are given)
.\.venv\Scripts\python.exe -m scripts.intake.add_photo "pho-bo" path\to\new1.jpg path\to\new2.jpg --replace-all

# Delete one slot (renumbers higher slots down, and removes the folder if it becomes empty)
.\.venv\Scripts\python.exe -m scripts.intake.add_photo "banh-bao" --delete-slot 2

# Preview destination additions, replacements, renames, or removals without writing
.\.venv\Scripts\python.exe -m scripts.intake.add_photo "Banh Flan Ca Phe" --delete-slot 1 --dry-run
```
Always prefer passing original source files rather than existing `.webp` files when replacing/rotating to avoid double lossy WebP compression. Then review and commit the updated `public/images/<slug>/<n>.webp` files to `dev` and merge to `main`.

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

### CLI Flags (`python -m scripts.intake.add_photo`)

| Argument / Flag | Required | Default | Behavior |
| :--- | :--- | :--- | :--- |
| `recipe` | Yes | — | Recipe slug (e.g., `banh-flan-ca-phe`) or title (normalized via `slugify_recipe_title`). |
| `photos` | Conditional | `[]` | One or more local image file paths (`.jpg`, `.png`, `.heic`, `.webp`, etc.); required unless `--delete-slot` is used. |
| `--images-root` | No | `public/images` | Output root for per-slug `<n>.webp` folders. |
| `--slot` | No | `None` | Replace one existing `<N>.webp` slot (mutually exclusive with `--replace-all` / `--delete-slot`; requires `1` photo and existing `<N>.webp`). |
| `--replace-all` | No | `False` | Replace all existing `<n>.webp` photos (`1..k`) and remove any trailing higher-numbered `.webp` slots (`> k`). Mutually exclusive with `--slot` / `--delete-slot`. |
| `--delete-slot` | No | `None` | Delete existing `<N>.webp`, renumber higher slots down (`1..k`), and remove empty `<slug>/` directory. Mutually exclusive with `--slot` / `--replace-all`; takes no `photos` or `--rotate`. |
| `--rotate` | No | `0` | Extra clockwise rotation in degrees (`90`, `180`, `270`) applied after EXIF orientation transposition. |
| `--dry-run` | No | `False` | Validates inputs and prints planned additions, replacements, renames, or removals without writing or deleting files. |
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
- **Row skipped (`Duplicate Slug`, `Recipe Not Found`, `Update Requires Photos`, `Unsupported Mode`, `Invalid Email`, `Invalid Recipe`):** Logged to `"Skipped / Errors"` with timestamp and reason, then deleted from `Form Responses 1`. For `New` submissions, `validate_and_parse_row()` rejects rows as `Invalid Recipe` if `Recipe Name` is blank or produces an empty slug, if `Recipe Type` is blank, or if **both** ingredients (across all four `Ingredients - *` columns) and `Instructions` are empty. To retry after fixing data, delete the entry from `"Skipped / Errors"` (if re-entered in `Form Responses 1`) or submit a fresh Form entry.
- **Database insert failure (`exit 1`):** `insert_recipe_atomic` rolls back the 4-table transaction (`BEGIN`/`ROLLBACK`) and **leaves the row in `Form Responses 1`** so the next run retries it cleanly.
- **Photo download, decode, or ref error:** Logs a warning to output and `"Added to DB"` (`Warnings` column), skips only the bad photo, and **still ingests new recipes** (for photo-only `Update` rows where *all* photos fail, the row is logged to `"Skipped / Errors"` instead). Drive downloads check metadata `mimeType` (`image/*` or `application/octet-stream`) and `size`, and abort chunked downloads if buffered bytes exceed `25 MiB` (`<= 40,000,000` pixel decode limit). Local `add_photo` runs pre-check non-empty files `<= 25 MiB` and stage all WebP conversions before replacing or deleting existing `<n>.webp` files, so batch errors leave existing photos intact. Add, replace, or delete `.webp` photos anytime via photo-only `Update` or `python -m scripts.intake.add_photo`.
- **Unlinked or non-conforming `public/images/` assets:** `audit_images_root()` warns on orphaned `<slug>/` folders not in MotherDuck, loose files directly under `public/images/`, empty `<slug>/` folders, and entries inside `<slug>/` not matching `<n>.webp` (emitting `::warning::` annotations when `GITHUB_ACTIONS=true`). Assets are **not** auto-deleted and should be cleaned up manually.
- **Google Sheets formula safety:** Log appends use `valueInputOption="RAW"` so user-supplied values starting with `=`, `+`, `-`, or `@` are stored literally.

---

## 7. References

- Entrypoint & CLI: [intake/__main__.py](intake/__main__.py), [intake/cli.py](intake/cli.py), [intake/add_photo.py](intake/add_photo.py), [export_recipes.py](export_recipes.py) (build-time MotherDuck → `src/data/recipes.json` exporter used by `deploy.yml`)
- Parsing & Slugification: [intake/parser.py](intake/parser.py), [intake/slugify.py](intake/slugify.py)
- Persistence & Images: [intake/db.py](intake/db.py), [intake/images.py](intake/images.py), [intake/sheets_drive.py](intake/sheets_drive.py)
- Astro Slug Parity: [../src/lib/recipes.ts](../src/lib/recipes.ts) (`slugifyRecipeTitle`)
- Dependencies & Tests: [../requirements.txt](../requirements.txt), [../tests/intake/](../tests/intake/), [../tests/test_export_recipes.py](../tests/test_export_recipes.py)
- Architecture Decisions: [../DECISIONS.md](../DECISIONS.md) (`DEC-009`, `DEC-010`, `DEC-011`, `DEC-012`, `DEC-014`, `DEC-015`, `DEC-016`, `DEC-019`, `DEC-020`)
- GitHub Workflows: [../.github/workflows/intake.yml](../.github/workflows/intake.yml), [../.github/workflows/deploy.yml](../.github/workflows/deploy.yml)
