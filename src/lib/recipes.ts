import fs from 'node:fs';
import path from 'node:path';
import type { IngredientCategory, Recipe } from '../types/recipe';
import { normalizeSearchText } from './search';

const IMAGES_ROOT = path.resolve(process.cwd(), 'public', 'images');
const RECIPES_JSON_PATH = path.resolve(process.cwd(), 'src', 'data', 'recipes.json');
const SAFE_SLUG_RE = /^[a-z0-9-]+$/;
const WEBP_INDEX_RE = /^([1-9]\d*)\.webp$/;

export const INGREDIENT_CATEGORIES: ReadonlyArray<{
  key: IngredientCategory;
  label: string;
}> = [
  { key: 'meat', label: 'Meat' },
  { key: 'veggie', label: 'Veggie' },
  { key: 'fruit', label: 'Fruit' },
  { key: 'other', label: 'Other' },
];

export function normalizeTag(value: string): string {
  return value.trim().toLowerCase().replace(/\s+/g, '-');
}

/**
 * Converts a recipe title into its canonical URL and `public/images/<slug>/` key.
 * Must stay aligned with `scripts/intake/slugify.py`.
 */
export function slugifyRecipeTitle(title: string): string {
  const withoutTrailingParen = title.trim().replace(/\s+\([^()]*\)$/, '');
  return normalizeSearchText(withoutTrailingParen)
    .replace(/['’]/g, '')
    .replace(/&/g, ' and ')
    .replace(/[^a-z0-9]+/g, '-')
    .replace(/^-+|-+$/g, '');
}

function readDirEntries(dirPath: string) {
  try {
    return fs.readdirSync(dirPath, { withFileTypes: true });
  } catch {
    return [];
  }
}

/**
 * Discovers numbered `.webp` recipe images under `public/images/<slug>/`.
 */
export function getRecipeImages(slug: string): string[] {
  if (!SAFE_SLUG_RE.test(slug)) {
    return [];
  }

  return readDirEntries(path.join(IMAGES_ROOT, slug))
    .filter((entry) => entry.isFile())
    .map((entry) => {
      const match = WEBP_INDEX_RE.exec(entry.name);
      return match ? { name: entry.name, order: Number(match[1]) } : null;
    })
    .filter((item): item is { name: string; order: number } => item !== null)
    .sort((a, b) => a.order - b.order || a.name.localeCompare(b.name))
    .map(({ name }) => `/images/${slug}/${name}`);
}

/**
 * Audits `public/images/` against loaded recipes for unlinked, loose, empty, or misnamed assets.
 */
export function auditPublicImages(recipes: readonly Recipe[]): string[] {
  const topEntries = readDirEntries(IMAGES_ROOT).sort((a, b) =>
    a.name.localeCompare(b.name)
  );
  if (topEntries.length === 0) {
    return [];
  }

  const knownSlugs = new Set(recipes.map((recipe) => recipe.slug));
  const warnings: string[] = [];

  for (const entry of topEntries) {
    if (!entry.isDirectory()) {
      warnings.push(
        `Loose file directly in public/images (expected <slug>/<n>.webp): public/images/${entry.name}`
      );
      continue;
    }

    const children = readDirEntries(path.join(IMAGES_ROOT, entry.name)).sort((a, b) =>
      a.name.localeCompare(b.name)
    );
    if (!knownSlugs.has(entry.name)) {
      warnings.push(
        `Orphaned image directory not linked to any recipe: public/images/${entry.name}`
      );
    } else if (children.length === 0) {
      warnings.push(
        `Empty recipe image directory (no images found): public/images/${entry.name}`
      );
    }

    for (const child of children) {
      if (!child.isFile() || !WEBP_INDEX_RE.test(child.name)) {
        warnings.push(
          `Non-conforming entry inside recipe image directory (expected <n>.webp): public/images/${entry.name}/${child.name}`
        );
      }
    }
  }

  return warnings;
}

function escapeGitHubActionValue(value: string): string {
  return value.replace(/%/g, '%25').replace(/\r/g, '%0D').replace(/\n/g, '%0A');
}

/**
 * Logs build-time warnings (and GitHub Actions annotations in CI) for unlinked `public/images/` assets.
 */
export function warnOnUnlinkedPublicImages(recipes: readonly Recipe[]): string[] {
  const warnings = auditPublicImages(recipes);
  const inGitHubActions = process.env.GITHUB_ACTIONS?.toLowerCase() === 'true';

  for (const warning of warnings) {
    console.warn(`[images-audit] ${warning}`);
    if (inGitHubActions) {
      console.log(`::warning::${escapeGitHubActionValue(warning)}`);
    }
  }

  return warnings;
}

let cachedRecipesPromise: Promise<Recipe[]> | null = null;

function loadExportedRecipes(): Recipe[] {
  if (!fs.existsSync(RECIPES_JSON_PATH)) {
    throw new Error(
      `Missing exported recipe data at ${RECIPES_JSON_PATH}. Run "python -m scripts.export_recipes" with MOTHERDUCK_TOKEN set before building.`
    );
  }

  const raw = fs.readFileSync(RECIPES_JSON_PATH, 'utf-8');
  const parsed: unknown = JSON.parse(raw);
  if (!Array.isArray(parsed)) {
    throw new Error(
      `Invalid exported recipe data in ${RECIPES_JSON_PATH}: expected a JSON array.`
    );
  }
  return parsed as Recipe[];
}

/**
 * Single data adapter for recipes.
 * Loads recipes exported from MotherDuck via `scripts/export_recipes.py`
 * and enriches each entry with images from `public/images/<slug>/`.
 * Memoizes the in-flight promise so static builds read recipes only once.
 */
export function getAllRecipes(): Promise<Recipe[]> {
  if (!cachedRecipesPromise) {
    cachedRecipesPromise = Promise.resolve().then(() =>
      loadExportedRecipes().map((recipe) => {
        const slug = slugifyRecipeTitle(recipe.title) || recipe.slug;
        const mealTag = normalizeTag(recipe.meal_type);
        const normalizedTags = recipe.tags.map(normalizeTag).filter(Boolean);
        const uniqueTags = Array.from(
          new Set(mealTag ? [mealTag, ...normalizedTags] : normalizedTags)
        );
        return {
          ...recipe,
          slug,
          images: getRecipeImages(slug),
          tags: uniqueTags,
        };
      })
    ).catch((err) => {
      cachedRecipesPromise = null;
      throw err;
    });
  }
  return cachedRecipesPromise;
}

export interface TagCount {
  tag: string;
  count: number;
}

function compareTagCounts(a: TagCount, b: TagCount): number {
  return b.count - a.count || a.tag.localeCompare(b.tag);
}

export async function getAllTags(): Promise<TagCount[]> {
  const recipes = await getAllRecipes();
  const counts = new Map<string, number>();

  for (const recipe of recipes) {
    for (const tag of recipe.tags) {
      counts.set(tag, (counts.get(tag) ?? 0) + 1);
    }
  }

  return Array.from(counts.entries())
    .map(([tag, count]) => ({ tag, count }))
    .sort(compareTagCounts);
}

/**
 * Splits tags into `meal_type` tags and remaining tags, both sorted by frequency.
 */
export async function getGroupedTags(): Promise<{
  mealTags: TagCount[];
  otherTags: TagCount[];
}> {
  const recipes = await getAllRecipes();
  const mealTypeSet = new Set<string>();
  const counts = new Map<string, number>();

  for (const recipe of recipes) {
    const mealTag = normalizeTag(recipe.meal_type);
    if (mealTag) mealTypeSet.add(mealTag);

    for (const tag of recipe.tags) {
      counts.set(tag, (counts.get(tag) ?? 0) + 1);
    }
  }

  const mealTags: TagCount[] = [];
  const otherTags: TagCount[] = [];

  for (const [tag, count] of counts.entries()) {
    if (mealTypeSet.has(tag)) {
      mealTags.push({ tag, count });
    } else {
      otherTags.push({ tag, count });
    }
  }

  mealTags.sort(compareTagCounts);
  otherTags.sort(compareTagCounts);

  return { mealTags, otherTags };
}

export function getSearchableText(recipe: Recipe): string {
  const ingredientNames = INGREDIENT_CATEGORIES.flatMap(
    ({ key }) => recipe.ingredients[key]
  );
  return [recipe.title, recipe.meal_type, ...recipe.tags, ...ingredientNames]
    .map((part) => normalizeSearchText(part).replace(/\s+/g, ' ').trim())
    .filter(Boolean)
    .join(' | ');
}
