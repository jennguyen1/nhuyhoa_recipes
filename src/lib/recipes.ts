import { mockRecipes } from '../data/mockRecipes';
import type { IngredientCategory, Recipe } from '../types/recipe';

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
 * Returns deduplicated, normalized tags with `meal_type` included as a tag.
 */
export function getRecipeTags(recipe: Pick<Recipe, 'tags' | 'meal_type'>): string[] {
  const seen = new Set<string>();
  const result: string[] = [];

  for (const rawTag of recipe.tags) {
    const tag = normalizeTag(rawTag);
    if (tag && !seen.has(tag)) {
      seen.add(tag);
      result.push(tag);
    }
  }

  const mealTag = normalizeTag(recipe.meal_type);
  if (mealTag && !seen.has(mealTag)) {
    seen.add(mealTag);
    result.push(mealTag);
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

export async function getAllTags(): Promise<Array<{ tag: string; count: number }>> {
  const recipes = await getAllRecipes();
  const counts = new Map<string, number>();

  for (const recipe of recipes) {
    for (const tag of recipe.tags) {
      counts.set(tag, (counts.get(tag) ?? 0) + 1);
    }
  }

  return Array.from(counts.entries())
    .map(([tag, count]) => ({ tag, count }))
    .sort((a, b) => b.count - a.count || a.tag.localeCompare(b.tag));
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
    .join(' ')
    .toLowerCase();
}
