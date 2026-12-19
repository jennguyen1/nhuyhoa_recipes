export type IngredientCategory = 'meat' | 'veggie' | 'fruit' | 'other';

export interface Recipe {
  slug: string;
  title: string;
  meal_type: string;
  youtube?: string;
  tags: string[];
  images: string[];
  ingredients: {
    meat: string[];
    veggie: string[];
    fruit: string[];
    other: string[];
  };
  instructions: string[];
}
