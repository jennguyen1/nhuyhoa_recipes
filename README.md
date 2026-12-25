# nhuyhoa recipes

Static family recipe site built with [Astro](https://astro.build/) and deployed to GitHub Pages.

- **Live site:** [jennguyen1.github.io/nhuyhoa_recipes](https://jennguyen1.github.io/nhuyhoa_recipes)
- **Data source:** Recipe database
- **Images:** Resized, EXIF-stripped `.webp` files committed under `public/images/<slug>/<n>.webp`

## What's on the Site

- **Home (`/`):** Browse all recipes, search by name or ingredient (supports accents, quoted phrases, and plurals), and filter by meal type or tag (shareable via `/?tag=<tag>`).
- **Recipe pages (`/recipes/[slug]`):** View photos, ingredients (with an optional `0`–`10×` scale multiplier when amounts are provided using `ingredient | amount unit` in the form), step-by-step instructions, a YouTube link when available, save as a favorite, add to your grocery list, or turn on Cook Mode to keep the screen awake.
- **Grocery list (`/groceries`):** Combines ingredients from your saved recipes in your browser, lets you check items off, and copies a clean flat list for pasting into Apple Notes.
- **Bonus pages (`/hungry` & `/404`):** A fun showcase page.

## How It Works

Two separate GitHub Actions workflows keep the site up to date:

1. **Recipe Intake** ([.github/workflows/intake.yml](.github/workflows/intake.yml)) — runs on the **1st and 15th** of each month at `07:09 UTC` (or manually via a dry-run or live workflow trigger):
   - Validates new form submissions (checks trusted submitters, submission mode, required fields, and duplicate recipe names).
   - Saves new recipes to the database and converts uploaded photos into optimized `.webp` files under `public/images/<slug>/`.
   - Commits new photos to `dev` and merges them into `main`.
   - See [scripts/README.md](scripts/README.md) for full usage, Sheet contract, and recovery steps.
2. **Deploy Astro to GitHub Pages** ([.github/workflows/deploy.yml](.github/workflows/deploy.yml)) — runs on the **3rd and 17th** of each month at `07:09 UTC`, on pushes to `dev`/`main`, or via manual `workflow_dispatch`:
   - Exports live recipes from the database into a temporary build file (no mock fallback).
   - Builds the static site, type-checks TypeScript, and verifies Python/TypeScript slug & tag parity.
   - Deploys the built site to GitHub Pages on `main`.

> **Note:** GitHub automatically disables scheduled workflows after 60 days of repository inactivity.

## Project Layout

- `src/` — Astro pages, components, layouts, styles, and TypeScript helpers (`src/lib/recipes.ts`, `src/lib/search.ts`, `src/lib/storage.ts`, `src/lib/paths.ts`)
- `scripts/export_recipes.py` — Build-time database → JSON exporter
- `scripts/intake/` — Python intake pipeline and local `add_photo` CLI (documented in [scripts/README.md](scripts/README.md))
- `tests/` — Python `unittest` suite, `tests/check_parity.mjs`, and shared `tests/parity_cases.json`
- `public/images/<slug>/` — Recipe photos (`<n>.webp`) committed to Git
- `.github/workflows/` — `deploy.yml` and `intake.yml`

## References

- [scripts/README.md](scripts/README.md) — Intake pipeline & local photo CLI documentation
- [DECISIONS.md](DECISIONS.md) — Architecture and design decision log
