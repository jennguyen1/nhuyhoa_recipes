export type IngredientCategory = 'meat' | 'veggie' | 'fruit' | 'other';

export interface IngredientItem {
  name: string;
  amount?: string;
  note?: string;
}

export interface Recipe {
  slug: string;
  title: string;
  tags: string[];
  images: string[];
  ingredients: {
    meat: IngredientItem[];
    veggie: IngredientItem[];
    fruit: IngredientItem[];
    other: IngredientItem[];
  };
  instructions: string[];
  description?: string;
  prepTime?: string;
  cookTime?: string;
  servings?: number;
  notes?: string;
}
