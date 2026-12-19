import { mockRecipes } from '../data/mockRecipes';
import type { IngredientCategory, Recipe } from '../types/recipe';
import { normalizeSearchText } from './search';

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
 * Returns deduplicated, normalized tags with `meal_type` placed first.
 */
export function getRecipeTags(recipe: Pick<Recipe, 'tags' | 'meal_type'>): string[] {
  const seen = new Set<string>();
  const result: string[] = [];

  const mealTag = normalizeTag(recipe.meal_type);
  if (mealTag) {
    seen.add(mealTag);
    result.push(mealTag);
  }

  for (const rawTag of recipe.tags) {
    const tag = normalizeTag(rawTag);
    if (tag && !seen.has(tag)) {
      seen.add(tag);
      result.push(tag);
    }
  }

  return result;
}

/**
 * Single data adapter for recipes.
 * Currently backed by mockRecipes; swap this implementation for MotherDuck later.
 */
export async function getAllRecipes(): Promise<Recipe[]> {
  return mockRecipes.map((recipe) => ({
    ...recipe,
    tags: getRecipeTags(recipe),
  }));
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
