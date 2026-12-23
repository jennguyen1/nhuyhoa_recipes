export type ThemeMode = 'light' | 'dark';

const STORAGE_KEYS = {
  theme: 'nhuyhoa_theme',
  favorites: 'nhuyhoa_favorites',
  shoppingRecipes: 'nhuyhoa_shopping_recipes',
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

export function getShoppingRecipes(): string[] {
  const data = readJson<unknown>(STORAGE_KEYS.shoppingRecipes, []);
  return Array.isArray(data) ? data.filter((item): item is string => typeof item === 'string') : [];
}

export function isInShoppingList(slug: string): boolean {
  return getShoppingRecipes().includes(slug);
}

export function addRecipeToShoppingList(slug: string): string[] {
  const current = getShoppingRecipes();
  if (!current.includes(slug)) {
    const next = [...current, slug];
    writeJson(STORAGE_KEYS.shoppingRecipes, next);
    notifyStateChange();
    return next;
  }
  return current;
}

export function removeRecipeFromShoppingList(slug: string): string[] {
  const next = getShoppingRecipes().filter((item) => item !== slug);
  writeJson(STORAGE_KEYS.shoppingRecipes, next);
  notifyStateChange();
  return next;
}

export function toggleShoppingRecipe(slug: string): boolean {
  const current = new Set(getShoppingRecipes());
  let active = false;
  if (current.has(slug)) {
    current.delete(slug);
    active = false;
  } else {
    current.add(slug);
    active = true;
  }
  writeJson(STORAGE_KEYS.shoppingRecipes, Array.from(current));
  notifyStateChange();
  return active;
}

export function clearShoppingList(): string[] {
  writeJson(STORAGE_KEYS.shoppingRecipes, []);
  clearCheckedShoppingItems();
  notifyStateChange();
  return [];
}

export function getShoppingRecipeCount(validSlugs?: ReadonlySet<string>): number {
  const slugs = getShoppingRecipes();
  return validSlugs ? slugs.filter((slug) => validSlugs.has(slug)).length : slugs.length;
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
