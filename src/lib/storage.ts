export const DAYS_OF_WEEK = [
  'Mon',
  'Tue',
  'Wed',
  'Thu',
  'Fri',
  'Sat',
  'Sun',
] as const;

export type DayOfWeek = (typeof DAYS_OF_WEEK)[number];
export type MealPlan = Record<DayOfWeek, string[]>;
export type ThemeMode = 'light' | 'dark';

const STORAGE_KEYS = {
  theme: 'nhuyhoa_theme',
  favorites: 'nhuyhoa_favorites',
  mealPlan: 'nhuyhoa_meal_plan',
  shoppingChecked: 'nhuyhoa_shopping_checked',
} as const;

function readJson<T>(key: string, fallback: T): T {
  try {
    const raw = window.localStorage.getItem(key);
    if (!raw) return fallback;
    return JSON.parse(raw) as T;
  } catch {
    return fallback;
  }
}

function writeJson<T>(key: string, value: T): void {
  try {
    window.localStorage.setItem(key, JSON.stringify(value));
  } catch {
    // Ignore storage quota or privacy-mode errors gracefully
  }
}

export function getTheme(): ThemeMode {
  try {
    const saved = window.localStorage.getItem(STORAGE_KEYS.theme);
    return saved === 'dark' ? 'dark' : 'light';
  } catch {
    return 'light';
  }
}

export function setTheme(theme: ThemeMode): void {
  document.documentElement.setAttribute('data-theme', theme);
  try {
    window.localStorage.setItem(STORAGE_KEYS.theme, theme);
  } catch {
    // Ignore storage errors
  }
}

export function getFavorites(): string[] {
  const data = readJson<unknown>(STORAGE_KEYS.favorites, []);
  return Array.isArray(data) ? data.filter((item): item is string => typeof item === 'string') : [];
}

export function isFavorite(slug: string): boolean {
  return getFavorites().includes(slug);
}

export function toggleFavorite(slug: string): boolean {
  const current = new Set(getFavorites());
  let active = false;
  if (current.has(slug)) {
    current.delete(slug);
    active = false;
  } else {
    current.add(slug);
    active = true;
  }
  writeJson(STORAGE_KEYS.favorites, Array.from(current));
  notifyStateChange();
  return active;
}

export function emptyMealPlan(): MealPlan {
  return {
    Mon: [],
    Tue: [],
    Wed: [],
    Thu: [],
    Fri: [],
    Sat: [],
    Sun: [],
  };
}

export function getMealPlan(): MealPlan {
  const stored = readJson<Partial<Record<DayOfWeek, unknown>>>(STORAGE_KEYS.mealPlan, {});
  const plan = emptyMealPlan();
  for (const day of DAYS_OF_WEEK) {
    const list = stored[day];
    if (Array.isArray(list)) {
      plan[day] = list.filter((slug): slug is string => typeof slug === 'string');
    }
  }
  return plan;
}

export function addRecipeToDay(day: DayOfWeek, slug: string): MealPlan {
  const plan = getMealPlan();
  if (!plan[day].includes(slug)) {
    plan[day] = [...plan[day], slug];
    writeJson(STORAGE_KEYS.mealPlan, plan);
    notifyStateChange();
  }
  return plan;
}

export function removeRecipeFromDay(day: DayOfWeek, slug: string): MealPlan {
  const plan = getMealPlan();
  plan[day] = plan[day].filter((item) => item !== slug);
  writeJson(STORAGE_KEYS.mealPlan, plan);
  notifyStateChange();
  return plan;
}

export function clearMealPlan(): MealPlan {
  const plan = emptyMealPlan();
  writeJson(STORAGE_KEYS.mealPlan, plan);
  notifyStateChange();
  return plan;
}

export function getPlannedRecipeCount(): number {
  const plan = getMealPlan();
  return DAYS_OF_WEEK.reduce((sum, day) => sum + plan[day].length, 0);
}

export function getCheckedShoppingItems(): Record<string, boolean> {
  const data = readJson<unknown>(STORAGE_KEYS.shoppingChecked, {});
  if (typeof data !== 'object' || data === null) return {};
  const result: Record<string, boolean> = {};
  for (const [k, v] of Object.entries(data)) {
    if (typeof v === 'boolean') result[k] = v;
  }
  return result;
}

export function setShoppingItemChecked(itemKey: string, checked: boolean): void {
  const current = getCheckedShoppingItems();
  if (checked) {
    current[itemKey] = true;
  } else {
    delete current[itemKey];
  }
  writeJson(STORAGE_KEYS.shoppingChecked, current);
}

export function clearCheckedShoppingItems(): void {
  writeJson(STORAGE_KEYS.shoppingChecked, {});
}

export function notifyStateChange(): void {
  window.dispatchEvent(new CustomEvent('nhuyhoa:state-change'));
}
