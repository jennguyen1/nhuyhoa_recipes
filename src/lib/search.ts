/**
 * Normalizes text for accent-insensitive, case-insensitive recipe search
 * (including Vietnamese diacritics and đ/Đ).
 */
export function normalizeSearchText(value: string): string {
  return value
    .normalize('NFD')
    .replace(/[\u0300-\u036f]/g, '')
    .replace(/đ/g, 'd')
    .replace(/Đ/g, 'D')
    .toLowerCase();
}

export interface ParsedSearchQuery {
  phrases: string[];
  words: string[];
}

/**
 * Parses a search query into exact quoted phrases and individual words.
 * Normalizes curly double quotes (e.g., iOS smart punctuation) to ASCII `"`.
 */
export function parseSearchQuery(rawQuery: string): ParsedSearchQuery {
  const phrases: string[] = [];
  const words: string[] = [];
  const normalized = normalizeSearchText(rawQuery)
    .replace(/[\u201c\u201d]/g, '"')
    .trim();
  if (!normalized) return { phrases, words };

  const remainder = normalized.replace(/"([^"]+)(?:"|$)/g, (_, inner: string) => {
    const cleanPhrase = inner.replace(/\s+/g, ' ').trim();
    if (cleanPhrase) phrases.push(cleanPhrase);
    return ' ';
  });

  for (const token of remainder.replace(/"/g, ' ').split(/\s+/)) {
    if (token) words.push(token);
  }

  return { phrases, words };
}

function getWordVariants(word: string): string[] {
  const variants = new Set<string>([word]);
  if (word.length < 3) return [word];

  if (word.endsWith('ies') && word.length >= 4) {
    variants.add(`${word.slice(0, -3)}y`);
    variants.add(word.slice(0, -2));
  } else if (word.endsWith('y') && !/[aeiou]y$/.test(word)) {
    variants.add(`${word.slice(0, -1)}ies`);
  } else if (word.endsWith('ves') && word.length >= 5) {
    variants.add(`${word.slice(0, -3)}f`);
    variants.add(`${word.slice(0, -3)}fe`);
  } else if (word.endsWith('f') && word.length >= 4) {
    variants.add(`${word.slice(0, -1)}ves`);
  } else if (/(ches|shes|xes|zes|ses|oes)$/.test(word) && word.length >= 5) {
    variants.add(word.slice(0, -2));
    variants.add(word.slice(0, -1));
  } else if (word.endsWith('s') && !/(ss|us|is)$/.test(word) && word.length >= 4) {
    variants.add(word.slice(0, -1));
  }

  return Array.from(variants);
}

function matchesPhrase(searchableText: string, phrase: string): boolean {
  if (searchableText.includes(phrase)) return true;

  const parts = phrase.split(' ');
  const lastWord = parts[parts.length - 1];
  if (!lastWord) return false;

  const prefix = parts.slice(0, -1).join(' ');
  return getWordVariants(lastWord).some((variant) => {
    const candidate = prefix ? `${prefix} ${variant}` : variant;
    return searchableText.includes(candidate);
  });
}

/**
 * Returns true when pre-normalized `searchableText` satisfies all phrases and words in `rawQuery`.
 */
export function matchesSearchQuery(searchableText: string, rawQuery: string): boolean {
  const { phrases, words } = parseSearchQuery(rawQuery);
  if (phrases.length === 0 && words.length === 0) return true;

  for (const phrase of phrases) {
    if (!matchesPhrase(searchableText, phrase)) return false;
  }

  for (const word of words) {
    const matched = getWordVariants(word).some((variant) =>
      searchableText.includes(variant)
    );
    if (!matched) return false;
  }

  return true;
}
