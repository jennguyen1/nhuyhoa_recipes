/**
 * Joins a relative path with Astro's configured BASE_URL without duplicate slashes.
 * External URLs (http/https/data) are returned unchanged.
 */
export function withBase(path: string): string {
  if (/^(https?:)?\/\//i.test(path) || path.startsWith('data:')) {
    return path;
  }

  const base = import.meta.env.BASE_URL.replace(/\/+$/, '');
  const cleanPath = path.replace(/^\/+/, '');

  if (!cleanPath) {
    return `${base}/`;
  }

  return `${base}/${cleanPath}`;
}
