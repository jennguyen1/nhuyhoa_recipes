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

/**
 * Single data adapter for recipes.
 * Currently backed by mockRecipes; swap this implementation for MotherDuck later.
 */
export async function getAllRecipes(): Promise<Recipe[]> {
  return mockRecipes;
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
  const ingredientNames = INGREDIENT_CATEGORIES.flatMap(({ key }) =>
    recipe.ingredients[key].map((item) => item.name)
  );
  return [recipe.title, ...recipe.tags, ...ingredientNames]
    .join(' ')
    .toLowerCase();
}
