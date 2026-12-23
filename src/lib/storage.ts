export type ThemeMode = 'light' | 'dark';

const STORAGE_KEYS = {
  theme: 'nhuyhoa_theme',
  favorites: 'nhuyhoa_favorites',
  groceryRecipes: 'nhuyhoa_grocery_recipes',
  groceryChecked: 'nhuyhoa_grocery_checked',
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

export function getGroceryRecipes(): string[] {
  const data = readJson<unknown>(STORAGE_KEYS.groceryRecipes, []);
  return Array.isArray(data) ? data.filter((item): item is string => typeof item === 'string') : [];
}

export function addRecipeToGroceryList(slug: string): string[] {
  const current = getGroceryRecipes();
  if (!current.includes(slug)) {
    const next = [...current, slug];
    writeJson(STORAGE_KEYS.groceryRecipes, next);
    notifyStateChange();
    return next;
  }
  return current;
}

export function removeRecipeFromGroceryList(slug: string): string[] {
  const next = getGroceryRecipes().filter((item) => item !== slug);
  writeJson(STORAGE_KEYS.groceryRecipes, next);
  notifyStateChange();
  return next;
}

export function toggleGroceryRecipe(slug: string): boolean {
  const current = new Set(getGroceryRecipes());
  let active = false;
  if (current.has(slug)) {
    current.delete(slug);
    active = false;
  } else {
    current.add(slug);
    active = true;
  }
  writeJson(STORAGE_KEYS.groceryRecipes, Array.from(current));
  notifyStateChange();
  return active;
}

export function clearGroceryList(): string[] {
  writeJson(STORAGE_KEYS.groceryRecipes, []);
  clearCheckedGroceryItems();
  notifyStateChange();
  return [];
}

export function getGroceryRecipeCount(validSlugs?: ReadonlySet<string>): number {
  const slugs = getGroceryRecipes();
  return validSlugs ? slugs.filter((slug) => validSlugs.has(slug)).length : slugs.length;
}

export function getCheckedGroceryItems(): Record<string, boolean> {
  const data = readJson<unknown>(STORAGE_KEYS.groceryChecked, {});
  if (typeof data !== 'object' || data === null) return {};
  const result: Record<string, boolean> = {};
  for (const [k, v] of Object.entries(data)) {
    if (typeof v === 'boolean') result[k] = v;
  }
  return result;
}

export function setGroceryItemChecked(itemKey: string, checked: boolean): void {
  const current = getCheckedGroceryItems();
  if (checked) {
    current[itemKey] = true;
  } else {
    delete current[itemKey];
  }
  writeJson(STORAGE_KEYS.groceryChecked, current);
}

export function clearCheckedGroceryItems(): void {
  writeJson(STORAGE_KEYS.groceryChecked, {});
}

export function notifyStateChange(): void {
  window.dispatchEvent(new CustomEvent('nhuyhoa:state-change'));
}
