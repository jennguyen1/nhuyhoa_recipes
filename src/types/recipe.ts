export type IngredientCategory = 'meat' | 'veggie' | 'fruit' | 'other';

export interface IngredientDetail {
  item: string;
  amount?: string;
  unit?: string;
}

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
  ingredient_details?: {
    meat: IngredientDetail[];
    veggie: IngredientDetail[];
    fruit: IngredientDetail[];
    other: IngredientDetail[];
  };
  instructions: string[];
}
