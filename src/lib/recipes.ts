import fs from 'node:fs';
import path from 'node:path';
import { mockRecipes } from '../data/mockRecipes';
import type { IngredientCategory, Recipe } from '../types/recipe';
import { normalizeSearchText } from './search';

const IMAGES_ROOT = path.resolve(process.cwd(), 'public', 'images');
const SAFE_SLUG_RE = /^[a-z0-9-]+$/;
const WEBP_INDEX_RE = /^(\d+)\.webp$/i;

export const INGREDIENT_CATEGORIES: ReadonlyArray<{
  key: IngredientCategory;
  label: string;
}> = [
  { key: 'meat', label: 'Meat' },
  { key: 'veggie', label: 'Veggie' },
  { key: 'fruit', label: 'Fruit' },
  { key: 'other', label: 'Other' },
];

function normalizeTag(value: string): string {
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

/**
 * Discovers numbered `.webp` recipe images under `public/images/<slug>/`.
 */
export function getRecipeImages(slug: string): string[] {
  if (!SAFE_SLUG_RE.test(slug)) {
    return [];
  }

  const slugDir = path.join(IMAGES_ROOT, slug);
  let entries: fs.Dirent[];
  try {
    entries = fs.readdirSync(slugDir, { withFileTypes: true });
  } catch {
    return [];
  }

  return entries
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
 * Single data adapter for recipes.
 * Currently backed by mockRecipes; swap this implementation for MotherDuck later.
 */
export async function getAllRecipes(): Promise<Recipe[]> {
  return mockRecipes.map((recipe) => {
    const slug = slugifyRecipeTitle(recipe.title) || recipe.slug;
    const mealTag = normalizeTag(recipe.meal_type);
    const normalizedTags = recipe.tags.map(normalizeTag).filter(Boolean);
    return {
      ...recipe,
      slug,
      images: getRecipeImages(slug),
      tags: mealTag ? [mealTag, ...normalizedTags] : normalizedTags,
    };
  });
}

export async function getRecipeBySlug(slug: string): Promise<Recipe | undefined> {
  const recipes = await getAllRecipes();
  return recipes.find((recipe) => recipe.slug === slug);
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

export async function getRecipesByTag(tag: string): Promise<Recipe[]> {
  const recipes = await getAllRecipes();
  return recipes.filter((recipe) => recipe.tags.includes(tag));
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
