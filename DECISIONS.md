# DECISIONS.md

## DEC-001: Build & Preview via GitHub Actions Without Local Node.js
**Date:** 2026-12-18 | **Status:** Accepted | **Approved by:** Not recorded (legacy format)

- **Context & Decision:** Local environment has `git` and `python`, but not `node`/`npm`. Keep local tooling minimal and run `npm install`, `npm run build`, and `npx tsc --noEmit` in GitHub Actions ([.github/workflows/deploy.yml](.github/workflows/deploy.yml)).
- **Alternatives Rejected:** Installing Node.js locally and requiring `package-lock.json` for `npm ci`.
- **Trade-offs & Reversibility:** Avoids local Node installation and lockfile requirement (`npm ci` skipped when `package-lock.json` is absent), at the cost of slower commit-and-push feedback loops and no pre-push local build checks. *(Reversibility not recorded in original entry.)*
- **Affected Files / Symbols:** [.github/workflows/deploy.yml](.github/workflows/deploy.yml)

## DEC-002: GitHub Actions Workflow Uses Node 24 Actions & Branch-Ref Checkout
**Date:** 2026-12-18 | **Status:** Accepted | **Approved by:** Not recorded (legacy format)

- **Context & Decision:** `actions/checkout@v4` and `actions/setup-node@v4` triggered Node 20 deprecation notices, and initial shallow SHA checkout on the newly pushed `dev` branch failed with `couldn't find remote ref`. Upgrade to `actions/checkout@v6` (with `ref: ${{ github.ref }}` and `fetch-depth: 0`) and `actions/setup-node@v6` (`node-version: "24"`, `package-manager-cache: false`).
- **Alternatives Rejected:** Keeping `actions/checkout@v4` / `actions/setup-node@v4` or shallow SHA checkout on `dev`.
- **Trade-offs & Reversibility:** Eliminates Node 20 deprecation warnings and lockfile-less cache failures while fetching branch refs reliably. *(Reversibility not recorded in original entry.)*
- **Affected Files / Symbols:** [.github/workflows/deploy.yml](.github/workflows/deploy.yml)

## DEC-003: Restrict GitHub Pages Deployment to `main`
**Date:** 2026-12-18 | **Status:** Accepted | **Approved by:** Not recorded (legacy format)

- **Context & Decision:** The `github-pages` environment protection rule rejected deployments from `dev`. Keep `github-pages` restricted to `main`; run `build` + `tsc --noEmit` on both `dev` and `main`, and gate `upload-pages-artifact` and `deploy` with `if: github.ref == 'refs/heads/main'`.
- **Alternatives Rejected:** Deploying to `github-pages` from `dev` (rejected by environment protection rule).
- **Trade-offs & Reversibility:** `dev` acts as a safe CI check branch, and production deploys occur when `dev` is merged into `main`. *(Reversibility not recorded in original entry.)*
- **Affected Files / Symbols:** [.github/workflows/deploy.yml](.github/workflows/deploy.yml) (`build`, `upload-pages-artifact`, `deploy`)

## DEC-004: Align Recipe Model with Existing 4-Table Database Schema
**Date:** 2026-12-19 | **Status:** Accepted | **Approved by:** Not recorded (legacy format)

- **Context & Decision:** The existing recipe database has 4 tables (`recipes`, `tags`, `ingredients`, `instructions`) and will not be altered; it uses `meal_type` (snake_case) and optional `youtube`, stores ingredients as single strings by `i_type`, and does not store descriptions, prep/cook times, servings, kitchen notes, or images. Match `Recipe` ([src/types/recipe.ts](src/types/recipe.ts)) and [src/data/mockRecipes.ts](src/data/mockRecipes.ts) to those exact columns and conventions (`meal_type`, `youtube`, `string[]` ingredients), drop unsupported fields, and keep `images` in mock data temporarily until external image mapping is designed.
- **Alternatives Rejected:** Altering the 4-table database schema or retaining unsupported fields (descriptions, prep/cook times, servings, kitchen notes).
- **Trade-offs & Reversibility:** Simplifies the upcoming MotherDuck adapter in [src/lib/recipes.ts](src/lib/recipes.ts) with no database migration required, while requiring a separate image-storage solution. *(Reversibility not recorded in original entry.)*
- **Affected Files / Symbols:** [src/types/recipe.ts](src/types/recipe.ts) (`Recipe`), [src/data/mockRecipes.ts](src/data/mockRecipes.ts), [src/lib/recipes.ts](src/lib/recipes.ts)

## DEC-005: Replace 7-Day Meal Planner with Direct Shopping List
**Date:** 2026-12-19 | **Status:** Accepted | **Approved by:** Not recorded (legacy format)

- **Context & Decision:** Weekly day-by-day meal planning was unnecessary, while Favorites and the auto-grouped shopping list were the desired features. Remove `/planner` and day-of-week scheduling; replace them with `/shopping` ([src/pages/shopping.astro](src/pages/shopping.astro)) and direct `+ Shopping List` toggles on recipe cards and detail pages backed by `nhuyhoa_shopping_recipes` in `localStorage`.
- **Alternatives Rejected:** Keeping `/planner` and weekly day-by-day meal scheduling.
- **Trade-offs & Reversibility:** Fewer clicks to build a grocery list and a cleaner card/toolbar layout, with print controls marked `.no-print` for clean list printing *(print controls subsequently removed in DEC-008)*. *(Reversibility not recorded in original entry.)*
- **Affected Files / Symbols:** [src/pages/shopping.astro](src/pages/shopping.astro), `nhuyhoa_shopping_recipes`

## DEC-006: Cook Mode Respects Active Light/Dark Theme
**Date:** 2026-12-19 | **Status:** Accepted | **Approved by:** Not recorded (legacy format)

- **Context & Decision:** `body.cook-mode` previously forced a separate dark color palette even when the user had light mode selected. Remove the color overrides from `body.cook-mode` ([src/styles/global.css](src/styles/global.css)), keeping only typography/checkbox enlargement, photo hiding, and Screen Wake Lock behavior.
- **Alternatives Rejected:** Forcing a separate dark color palette in `body.cook-mode`.
- **Trade-offs & Reversibility:** Cook Mode preserves the user's chosen light or dark theme consistently across the site. *(Reversibility not recorded in original entry.)*
- **Affected Files / Symbols:** [src/styles/global.css](src/styles/global.css) (`body.cook-mode`)

## DEC-007: Meal Type as Grouped Tag & Smart Ingredient Search
**Date:** 2026-12-19 | **Status:** Accepted | **Approved by:** Not recorded (legacy format)

- **Context & Decision:** In MotherDuck, `recipes.meal_type` and `tags.tag` do not overlap, and adding ingredient tags (e.g., `#chicken`) would clutter the tag filter bar. Users also search with multi-word ingredient terms, quoted phrases, plurals, and unaccented Vietnamese terms. Prepend normalized `meal_type` to `recipe.tags` in `getAllRecipes()` ([src/lib/recipes.ts](src/lib/recipes.ts)) without duplicate checks (after cleaning duplicate meal types from [src/data/mockRecipes.ts](src/data/mockRecipes.ts)), group filters into **Meal** and **Tags** rows (`getGroupedTags()`), and implement [src/lib/search.ts](src/lib/search.ts) for accent-insensitive, multi-word `AND`, quoted-phrase, and common English singular/plural search.
- **Alternatives Rejected:** Adding ingredient tags (e.g., `#chicken`) to the tag filter bar.
- **Trade-offs & Reversibility:** Keeps tag pills focused on meal types and high-level categories while handling ingredient discovery through search. *(Reversibility not recorded in original entry.)*
- **Affected Files / Symbols:** [src/lib/recipes.ts](src/lib/recipes.ts) (`getAllRecipes()`, `getGroupedTags()`), [src/data/mockRecipes.ts](src/data/mockRecipes.ts), [src/lib/search.ts](src/lib/search.ts)

## DEC-008: Replace Printing with Flat Shopping List Copy Export
**Date:** 2026-12-19 | **Status:** Accepted | **Approved by:** Not recorded (legacy format)

- **Context & Decision:** Printing was not needed on recipe or shopping pages, and Apple Notes does not auto-convert pasted HTML/Unicode checkboxes from browsers into native tappable checklists. Remove all print buttons, `.no-print` classes, and `@media print` rules ([src/pages/recipes/[slug].astro](src/pages/recipes/%5Bslug%5D.astro), [src/pages/shopping.astro](src/pages/shopping.astro), [src/styles/global.css](src/styles/global.css)), and add an **Export unchecked only** toggle (checked by default) plus a **Copy** button on `/shopping` that copies a flat newline-separated list without category headers or blank lines.
- **Alternatives Rejected:** Retaining print buttons / `.no-print` / `@media print` rules, or exporting HTML/Unicode checkboxes and category headers.
- **Trade-offs & Reversibility:** Users can paste directly into Apple Notes and tap Checklist once to convert every line cleanly into a tappable item. *(Reversibility not recorded in original entry.)*
- **Affected Files / Symbols:** [src/pages/recipes/[slug].astro](src/pages/recipes/%5Bslug%5D.astro), [src/pages/shopping.astro](src/pages/shopping.astro), [src/styles/global.css](src/styles/global.css)

## DEC-009: Automated Weekly Intake, Git Image Storage & Chained Deploy
**Date:** 2026-12-19 | **Status:** Accepted | **Approved by:** Not recorded (legacy format)

- **Context & Decision:** Recipe submissions arrive via a Google Form (writing data to a Google Sheet and photos to Google Drive), while MotherDuck holds the 4-table recipe data without an image column and `main` deploys the static Astro site to GitHub Pages. Schedule a Python Intake workflow every Wednesday at `07:09 UTC` (`9 7 * * 3`) plus `workflow_dispatch` to ingest new Sheet rows into MotherDuck (skipping and flagging duplicate slugs) and download Drive uploads—converting `.heic`/`.jpg`/`.png` to resized `.webp`, stripping EXIF metadata, and renaming them into per-recipe folders under `public/images/<slug>/` using a shared recipe-name slugify rule. The workflow commits new images to `dev`, auto-merges `dev` → `main`, logs warnings for any `public/images/<slug>/` folders no longer matching a MotherDuck recipe (kept for manual cleanup), and automatically continues into the site Build & Deploy workflow. Sheet ingestion rules (`Approved` gate, status column, source of truth) remain pending review of the existing R script.
- **Alternatives Rejected:** External image hosting.
- **Trade-offs & Reversibility:** Avoids external image hosting and keeps MotherDuck data, `public/images/`, `dev`, and `main` synchronized automatically on deploy, while requiring a PR/merge-capable token for `dev` → `main` automation and manual removal of orphaned image folders when recipes are deleted from MotherDuck. *(Reversibility not recorded in original entry.)*
- **Affected Files / Symbols:** [.github/workflows/deploy.yml](.github/workflows/deploy.yml), `public/images/<slug>/`

## DEC-010: Consolidate Recipe Intake into Python & Define Sheet/DB/Image Contract
**Date:** 2026-12-19 | **Status:** Accepted | **Approved by:** User

- **Context & Decision:** Reviewing the legacy R/Python intake (`add_to_db.R` + `db_recipes.py`) revealed a `type` vs. `meal_type` mismatch, unparameterized SQL, fragile tag/line splitting, no multi-table transaction boundary, and missing photo processing. Consolidate intake completely into Python (`scripts/intake/`), using explicit column inserts (`recipes` uses `meal_type` and empty `youtube` `""`), parameterized SQL with a table allowlist, per-recipe `BEGIN`/`COMMIT`/`ROLLBACK` transactions, and `MOTHERDUCK_TOKEN` / `TRUSTED_SUBMITTER_EMAILS` passed via environment secrets. Enforce an email-only gate (no `Approved` checkbox) and `New`-only ingestion (`Update` rows skipped & flagged). Keep the Form Responses tab read-only except deleting processed rows bottom-up *after* appending to `"Added to DB"` or `"Skipped / Errors"`. Ingest recipes even when `'Photo(s)'` is empty or a photo fails to download/decode (logging a warning); convert valid photos to `.webp` (max `1600px` long edge, quality `82`, `ImageOps.exif_transpose()`, EXIF/GPS stripped) under `public/images/<slug>/`.
- **Alternatives Rejected:** Retaining R + `reticulate`, using Google Apps Script as the primary processor, rewriting intake in Node.js/TypeScript, writing a `Status` column or `Approved` checkbox onto the Form Responses tab, rejecting recipes without photos, and `1200px`/q80 or `2000px`/q85 image targets.
- **Trade-offs & Reversibility:** Removes R/`tidyverse` CI overhead and keeps Form Responses clean as an inbox queue, while requiring Google Sheet write access to delete processed rows after logging; reversible via Git and Sheet tabs. *(Refines pending intake rules from `DEC-009`.)*
- **Affected Files / Symbols:** `scripts/intake/` (`slugify.py`, `parser.py`, `db.py`, `images.py`, `sheets_drive.py`, `cli.py`), [requirements.txt](requirements.txt), [.github/workflows/deploy.yml](.github/workflows/deploy.yml) *(legacy `add_to_db.R` and `db_recipes.py` removed)*

## DEC-011: Canonical Recipe Slugification Rule Across Python and Astro
**Date:** 2026-12-19 | **Status:** Accepted | **Approved by:** User

- **Context & Decision:** MotherDuck's `recipes` table stores `recipe` (no `slug` column), so Python intake (duplicate-slug check and `public/images/<slug>/`) and Astro ([src/lib/recipes.ts](src/lib/recipes.ts)) must compute identical URL- and filesystem-safe slugs from `Recipe Name`. Canonical pipeline: trim whitespace → strip a trailing ` (...)` suffix (`\s+\([^()]*\)$`) → Unicode `NFD` decomposition + strip combining diacritics → map `đ`/`Đ` to `d` → lowercase → strip apostrophes (`'`/`’`) → replace `&` with ` and ` → collapse non-`[a-z0-9]` runs to `-` and trim edge hyphens → reject empty slugs.
- **Alternatives Rejected:** Stripping from the first ` (` to end-of-string (legacy R snippet `-[(].*$`), hyphenating apostrophes (`mom-s-pho`), hyphenating `&` (`mac-cheese`), and keeping Vietnamese diacritics in slugs.
- **Trade-offs & Reversibility:** Preserves parenthetical-free slugs matching [src/data/mockRecipes.ts](src/data/mockRecipes.ts) while avoiding mid-title truncation; two recipes differing only in a trailing `(...)` collide on slug and are caught by duplicate-slug detection. Reversing later requires renaming `public/images/<slug>/` directories.
- **Affected Files / Symbols:** [src/lib/recipes.ts](src/lib/recipes.ts) (`slugifyRecipeTitle`), `scripts/intake/slugify.py` (`slugify_recipe_title`), [src/lib/search.ts](src/lib/search.ts) (`normalizeSearchText`)


## DEC-012: Support Photo-Only Recipe Updates via Form and Local CLI
**Date:** 2026-12-19 | **Status:** Accepted | **Approved by:** User

- **Context & Decision:** `DEC-010` previously skipped all `Update` Form rows, leaving no automated way to add photos to existing photo-less recipes in MotherDuck. Enable photo-only `Update` submissions in `scripts/intake` (`New or Update = Update` with an existing slug and valid `Photo(s)`), add a local `python -m scripts.intake.add_photo` CLI helper, and share `next_image_index()` so new photos append as `<n>.webp` without overwriting existing files or modifying MotherDuck text tables. *(Refines `Update`-mode rule from `DEC-010`.)*
- **Alternatives Rejected:** Requiring manual one-off Pillow scripts or allowing full 4-table MotherDuck overwrites via Google Form before partial/replace semantics are designed.
- **Trade-offs & Reversibility:** Appending photos is safe and non-destructive, while removing/replacing individual photos and updating MotherDuck text columns remain separate future enhancements; reversible in `scripts/intake/`.
- **Affected Files / Symbols:** [scripts/intake/images.py](scripts/intake/images.py) (`next_image_index`, `save_local_recipe_photos`), [scripts/intake/parser.py](scripts/intake/parser.py) (`ParsedPhotoUpdate`, `_validate_photo_update_row`), [scripts/intake/cli.py](scripts/intake/cli.py) (`_process_photo_update_row`), [scripts/intake/add_photo.py](scripts/intake/add_photo.py), [scripts/README.md](scripts/README.md)

## DEC-013: Place "HUNGRY? LET'S EAT!" & `scary.gif` on `/hungry` and `/404` via Footer Link
**Date:** 2026-12-20 | **Status:** Accepted | **Approved by:** User

- **Context & Decision:** Placing the `442×750` (`16.1 MiB`) [public/scary.gif](public/scary.gif) on `/` would push the recipe search/grid down or bury it under 80+ cards and add `16.1 MiB` to everyday visits. Keep `/` as the instant recipe index and surface `"HUNGRY? LET'S EAT!"` with `scary.gif` at full `442×750` size on `/hungry` ([src/pages/hungry.astro](src/pages/hungry.astro)) and `/404` ([src/pages/404.astro](src/pages/404.astro)), linked from a centered footer in [src/layouts/BaseLayout.astro](src/layouts/BaseLayout.astro).
- **Alternatives Rejected:** Making `/` a splash welcome page with recipes moved to `/recipes`, embedding `scary.gif` in the `/` hero or global footer, using a modal popup, and re-encoding `scary.gif` (intentional slight load pause preserved).
- **Trade-offs & Reversibility:** Keeps everyday recipe browsing fast and the top navbar clean while adding one `16.1 MiB` asset to the repo; easy to relocate or optimize later.
- **Affected Files / Symbols:** [public/scary.gif](public/scary.gif), [src/components/HungryShowcase.astro](src/components/HungryShowcase.astro), [src/pages/hungry.astro](src/pages/hungry.astro), [src/pages/404.astro](src/pages/404.astro), [src/layouts/BaseLayout.astro](src/layouts/BaseLayout.astro), [src/styles/global.css](src/styles/global.css)

## DEC-014: Support `--slot`, `--replace-all`, `--rotate`, and Atomic Staging in Local `add_photo` CLI
**Date:** 2026-12-20 | **Status:** Accepted | **Approved by:** User

- **Context & Decision:** Reviewing and re-orienting individual recipe photos locally required replacing a specific `<N>.webp` slot or a whole recipe folder without WebP-to-WebP double compression or partial batch writes. Extend `python -m scripts.intake.add_photo` ([scripts/intake/add_photo.py](scripts/intake/add_photo.py)) and [scripts/intake/images.py](scripts/intake/images.py) (`apply_local_recipe_photos()`, `process_image_bytes()`) with mutually exclusive `--slot <N>` and `--replace-all` modes, optional clockwise `--rotate {90,180,270}` applied after `ImageOps.exif_transpose()`, pre-flight file size validation (`<= 25 MiB`), and staged WebP conversion prior to replacing or pruning canonical `<n>.webp` files.
- **Alternatives Rejected:** Adding slot/replace columns to the 12-column Google Form/Sheet intake contract (`Update` remains append-only), or rotating existing `.webp` files in place (causes double lossy compression).
- **Trade-offs & Reversibility:** Keeps Google Sheets ingestion non-destructive and schema-compatible while giving local runs safe single-slot and full-folder replacement; reversible within `scripts/intake/` and [scripts/README.md](scripts/README.md).
- **Affected Files / Symbols:** [scripts/intake/images.py](scripts/intake/images.py) (`process_image_bytes`, `apply_local_recipe_photos`, `save_local_recipe_photos`, `LocalPhotoResult`), [scripts/intake/add_photo.py](scripts/intake/add_photo.py), [tests/intake/test_images.py](tests/intake/test_images.py), [scripts/README.md](scripts/README.md)

## DEC-015: Support `--delete-slot` with Renumbering and Empty-Dir Cleanup in Local `add_photo` CLI
**Date:** 2026-12-20 | **Status:** Accepted | **Approved by:** User

- **Context & Decision:** Removing a single photo from a multi-photo recipe (or deleting the last photo) without re-uploading an entire folder previously required manual file deletion and renumbering. Add `--delete-slot <N>` (`delete_local_recipe_photo()` in [scripts/intake/images.py](scripts/intake/images.py) and [scripts/intake/add_photo.py](scripts/intake/add_photo.py)) to remove `<N>.webp`, renumber higher canonical slots sequentially (`1..k`), and remove `<slug>/` when empty while leaving Google Form/Sheets (`12` columns, read-only except processed row cleanup, `drive.readonly`) unchanged.
- **Alternatives Rejected:** Adding a delete mode or slot-number field to the Google Form/Sheet intake contract, or leaving numbering gaps / empty `<slug>/` directories on disk.
- **Trade-offs & Reversibility:** Keeps Google Form/Sheets non-destructive and `audit_images_root()` clean without extra Form columns, at the cost of handling slot deletions locally via CLI; reversible within `scripts/intake/` and [scripts/README.md](scripts/README.md).
- **Affected Files / Symbols:** [scripts/intake/images.py](scripts/intake/images.py) (`delete_local_recipe_photo`, `LocalPhotoResult`, `_validate_slug`), [scripts/intake/add_photo.py](scripts/intake/add_photo.py), [tests/intake/test_images.py](tests/intake/test_images.py), [scripts/README.md](scripts/README.md)

## DEC-016: Chain Weekly Intake to Pages Deploy via `workflow_call` and `GITHUB_TOKEN`
**Date:** 2026-12-20 | **Status:** Superseded by DEC-020 | **Approved by:** User

- **Context & Decision:** `GITHUB_TOKEN` pushes do not trigger `on: push` workflows, and photo-less recipe submissions produce no Git commit even though the site must rebuild from MotherDuck. Add `on.workflow_call` (with optional `ref` input defaulting to `refs/heads/main`) to [.github/workflows/deploy.yml](.github/workflows/deploy.yml), expose `added` / `photos_updated` counters via `$GITHUB_OUTPUT` in [scripts/intake/cli.py](scripts/intake/cli.py), and add [.github/workflows/intake.yml](.github/workflows/intake.yml) (`9 7 * * 3` + `workflow_dispatch` with `dry_run`) to commit `public/images/` changes to `dev`, merge `dev` → `main`, and invoke `deploy.yml` whenever images changed, `added > 0`, or `photos_updated > 0`.
- **Alternatives Rejected:** Creating and rotating a PAT secret (`AUTO_MERGE_TOKEN`) to trigger `on: push` and `gh workflow run`, or a hybrid PAT PR-merge + `workflow_call` setup.
- **Trade-offs & Reversibility:** Requires zero extra PAT secrets and handles photo-less runs in one workflow, while relying on `main` having no PR-only branch protection and blocking live `workflow_dispatch` runs from non-`main` branches (`dry_run: true` still works on `dev`); easily reversible in `.github/workflows/`.
- **Affected Files / Symbols:** [.github/workflows/intake.yml](.github/workflows/intake.yml), [.github/workflows/deploy.yml](.github/workflows/deploy.yml), [scripts/intake/cli.py](scripts/intake/cli.py) (`_write_github_outputs`), [tests/intake/test_db_and_cli.py](tests/intake/test_db_and_cli.py), [scripts/README.md](scripts/README.md)


## DEC-017: Treat MotherDuck `recipes.youtube` as Bare 11-Char Video IDs
**Date:** 2026-12-22 | **Status:** Accepted | **Approved by:** User

- **Context & Decision:** MotherDuck's `recipes.youtube` column stores bare 11-character YouTube video IDs (e.g., `qelKNMHsHPQ`), not full URLs. Add `getYouTubeUrl(videoId)` in [src/lib/paths.ts](src/lib/paths.ts) to validate `^[A-Za-z0-9_-]{11}$` and construct canonical `https://www.youtube.com/watch?v=<id>` links (returning `null` for empty/invalid values), align [src/data/mockRecipes.ts](src/data/mockRecipes.ts), and keep `scripts/intake/` inserting `""`. *(Clarifies `youtube` field format from `DEC-004`.)*
- **Alternatives Rejected:** URL-allowlist parsing for full `youtube.com` / `youtu.be` URLs (unnecessary since DB only holds bare IDs, and `youtu.be` adds a redirect/tracking params without hiding the ID).
- **Trade-offs & Reversibility:** Strict ID validation prevents broken relative links and unsafe `href` values with zero URL-parsing complexity; easily updated if full URLs are ever stored later.
- **Affected Files / Symbols:** [src/lib/paths.ts](src/lib/paths.ts) (`getYouTubeUrl`), [src/pages/recipes/[slug].astro](src/pages/recipes/%5Bslug%5D.astro), [src/data/mockRecipes.ts](src/data/mockRecipes.ts)

## DEC-018: Rename Shopping Route & Local State to Groceries
**Date:** 2026-12-23 | **Status:** Accepted | **Approved by:** User

- **Context & Decision:** Rename the shopping list feature to "grocery list" for consistent site copy and naming. Rename `src/pages/shopping.astro` → [src/pages/groceries.astro](src/pages/groceries.astro) (`/shopping` → `/groceries`), update CSS classes (`.grocery-*`), DOM IDs (`#grocery-*`, `#nav-grocery-badge`), `localStorage` keys (`nhuyhoa_shopping_recipes` / `nhuyhoa_shopping_checked` → `nhuyhoa_grocery_recipes` / `nhuyhoa_grocery_checked`), and helper names in [src/lib/storage.ts](src/lib/storage.ts). Also fix layout shifts by preserving `.container` horizontal padding on `.header-inner` (`padding-block: 0.5rem`) and reserving button widths (`min-width: 11.5rem` on `.recipe-toolbar .js-grocery-btn`, `min-width: 5.5rem` on `#copy-grocery-btn`). *(Refines route and key names from `DEC-005` and `DEC-008`.)*
- **Alternatives Rejected:** Keeping legacy `/shopping` route or `nhuyhoa_shopping_*` `localStorage` keys (adds permanent naming mismatch or migration shim complexity for a small personal site).
- **Trade-offs & Reversibility:** Renaming `localStorage` keys resets existing users' saved grocery lists once, and `/shopping` links are no longer served; easy to add a redirect or reverse if needed.
- **Affected Files / Symbols:** [src/pages/groceries.astro](src/pages/groceries.astro), [src/lib/storage.ts](src/lib/storage.ts), [src/components/RecipeCard.astro](src/components/RecipeCard.astro), [src/pages/recipes/[slug].astro](src/pages/recipes/%5Bslug%5D.astro), [src/layouts/BaseLayout.astro](src/layouts/BaseLayout.astro), [src/styles/global.css](src/styles/global.css)

## DEC-019: Export MotherDuck Recipes via Python Before Astro Build & Remove Mock Fallback
**Date:** 2026-12-23 | **Status:** Accepted | **Approved by:** User

- **Context & Decision:** Static Astro builds need live recipes from MotherDuck (`md:recipes`), while `node`/`npm` is not installed locally and `requirements.txt` already includes `duckdb`. Add [scripts/export_recipes.py](scripts/export_recipes.py) to reuse `connect_motherduck()` and `slugify_recipe_title()`, query all 4 tables, fail on empty or duplicate slugs, and write UTF-8 JSON atomically to gitignored `src/data/recipes.json`. Run it in [.github/workflows/deploy.yml](.github/workflows/deploy.yml) with `MOTHERDUCK_TOKEN` scoped strictly to that step before `npm run build`. Delete `src/data/mockRecipes.ts` and make [src/lib/recipes.ts](src/lib/recipes.ts) throw if `src/data/recipes.json` is missing or invalid (no mock fallback).
- **Alternatives Rejected:** Adding `@duckdb/node-api` directly to `package.json` (adds a native Node dependency that cannot be tested locally), committing exported `recipes.json` (duplicates DB state and causes merge conflicts), and falling back to `mockRecipes` when MotherDuck data is unavailable.
- **Trade-offs & Reversibility:** Zero new `package.json` dependencies and keeps local/CI export logic unit-testable in `.venv`, while adding a fast Python/`duckdb` step to `deploy.yml` and requiring `MOTHERDUCK_TOKEN` for builds; easy to swap behind `getAllRecipes()` later.
- **Affected Files / Symbols:** [scripts/export_recipes.py](scripts/export_recipes.py), [src/lib/recipes.ts](src/lib/recipes.ts) (`loadExportedRecipes`, `getAllRecipes`), [.github/workflows/deploy.yml](.github/workflows/deploy.yml), [.gitignore](.gitignore), [tests/test_export_recipes.py](tests/test_export_recipes.py) *(removed `src/data/mockRecipes.ts`)*

## DEC-020: Decouple Intake and Deploy onto Separate Monthly Schedules
**Date:** 2026-12-23 | **Status:** Accepted | **Approved by:** User

- **Context & Decision:** Calling `deploy.yml` from `intake.yml` via `workflow_call` would require explicitly forwarding `MOTHERDUCK_TOKEN` across workflows. Instead, remove `workflow_call` and run both workflows on separate schedules at `07:09 UTC`: [intake.yml](.github/workflows/intake.yml) on the 1st and 15th (`9 7 1,15 * *`), and [deploy.yml](.github/workflows/deploy.yml) on the 3rd and 17th (`9 7 3,17 * *`). Each workflow reads `secrets.MOTHERDUCK_TOKEN` directly without passing secrets between workflows. *(Supersedes `DEC-016`.)*
- **Alternatives Rejected:** Forwarding `MOTHERDUCK_TOKEN` via `workflow_call.secrets`, or passing exported `recipes.json` as an artifact between `intake.yml` and `deploy.yml`.
- **Trade-offs & Reversibility:** Fully decoupled workflows with a 2-day review window between intake and deploy and zero cross-workflow secret forwarding, at the cost of a delay until the 3rd or 17th (unless `deploy.yml` is run manually via `workflow_dispatch`) and a scheduled rebuild even when nothing changed. Easy to adjust cron expressions or restore `workflow_call` later.
- **Affected Files / Symbols:** [.github/workflows/intake.yml](.github/workflows/intake.yml), [.github/workflows/deploy.yml](.github/workflows/deploy.yml), [scripts/README.md](scripts/README.md)

## DEC-021: Remove `/tags` Archive Pages in Favor of Homepage `/?tag=` Filtering
**Date:** 2026-12-25 | **Status:** Accepted | **Approved by:** User

- **Context & Decision:** The homepage ([src/pages/index.astro](src/pages/index.astro)) already renders grouped `Meal` and `Tags` filter pills with counts and supports multi-tag `AND` filtering combined with search, making `/tags` and `/tags/[tag]` redundant. Delete `src/pages/tags/index.astro` and `src/pages/tags/[tag].astro`, remove the `Tags` nav link ([src/layouts/BaseLayout.astro](src/layouts/BaseLayout.astro)) and `Explore Tags` button ([src/components/HungryShowcase.astro](src/components/HungryShowcase.astro)), clean up unused `getAllTags()` and `.tag-pill-lg` / `.tag-archive-*` CSS rules, link card and detail tag pills to `/?tag=<tag>`, and initialize/sync `?tag=` query parameters on `/` (allowlisting against rendered filter buttons and normalizing unknown/duplicate params via `history.replaceState`).
- **Alternatives Rejected:** Keeping `/tags` and `/tags/[tag]` alongside homepage filtering, or rendering tag pills as plain non-clickable `<span>` badges (loses clickable tag navigation and shareable filtered URLs).
- **Trade-offs & Reversibility:** Simplifies navigation and removes static duplicate archive pages while keeping clickable tags and shareable URLs via `/?tag=<tag>`; previously bookmarked `/tags/<tag>` URLs are no longer served. Easy to restore from Git if needed.
- **Affected Files / Symbols:** [src/pages/index.astro](src/pages/index.astro) (`syncTagUrl`), [src/components/RecipeCard.astro](src/components/RecipeCard.astro), [src/pages/recipes/[slug].astro](src/pages/recipes/%5Bslug%5D.astro), [src/layouts/BaseLayout.astro](src/layouts/BaseLayout.astro), [src/components/HungryShowcase.astro](src/components/HungryShowcase.astro), [src/lib/recipes.ts](src/lib/recipes.ts), [src/styles/global.css](src/styles/global.css), [README.md](README.md) *(removed `src/pages/tags/index.astro` and `src/pages/tags/[tag].astro`)*


## DEC-022: Optional Ingredient Amount, Unit & Write-In Scaling Multiplier
**Date:** 2026-12-25 | **Status:** Accepted | **Approved by:** User

- **Context & Decision:** Previously `DEC-004` kept the 4-table MotherDuck schema without servings or ingredient amounts. Add two nullable columns to `ingredients` (`amount VARCHAR`, `unit VARCHAR`, defaulting to `NULL` for backwards compatibility) while leaving `recipes`, `tags`, and `instructions` untouched (no serving count). Parse Google Form ingredient lines as `ingredient | amount unit` using the `|` pipe separator in `parse_ingredient_entry()` ([scripts/intake/parser.py](scripts/intake/parser.py)) so ranges like `1-2` and hyphens in names do not collide with the delimiter. Keep `recipe.ingredients` name-only for `/groceries` and search, and export optional `ingredient_details` in [scripts/export_recipes.py](scripts/export_recipes.py) only when a recipe has at least one `amount` or `unit`. On [src/pages/recipes/[slug].astro](src/pages/recipes/%5Bslug%5D.astro), show a write-in **Scale** input (`0`–`10`, step `0.25`, default `1`) only when scalable amounts exist, rendering decimal-formatted amounts & units **after** the ingredient (`{item} — {amount} {unit}`) while preserving alphabetical sorting. *(Refines `DEC-004`.)*
- **Alternatives Rejected:** Adding a `servings` column/count to `recipes`, using `DOUBLE` for `amount` (cannot store ranges like `1-2` cleanly), displaying fractions instead of decimals, parsing leading amounts from free-text strings, using `-` as the Form delimiter, and placing scaled amounts before ingredient names.
- **Trade-offs & Reversibility:** Fully backwards-compatible with legacy `NULL` rows, keeps `/groceries` and search clean, and supports ranges like `1-2` → `2-4` cleanly; non-numeric amounts remain unscaled as-is. Reversible via code revert and ignoring/dropping the nullable columns.
- **Affected Files / Symbols:** [scripts/intake/parser.py](scripts/intake/parser.py) (`parse_ingredient_entry`), [scripts/intake/db.py](scripts/intake/db.py), [scripts/export_recipes.py](scripts/export_recipes.py), [src/types/recipe.ts](src/types/recipe.ts) (`IngredientDetail`), [src/pages/recipes/[slug].astro](src/pages/recipes/%5Bslug%5D.astro), [src/styles/global.css](src/styles/global.css), [tests/intake/test_parser.py](tests/intake/test_parser.py), [tests/intake/test_db_and_cli.py](tests/intake/test_db_and_cli.py), [tests/test_export_recipes.py](tests/test_export_recipes.py)
