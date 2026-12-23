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

const YOUTUBE_ID_RE = /^[A-Za-z0-9_-]{11}$/;

/**
 * Builds a canonical YouTube watch URL from a bare 11-character video ID stored in MotherDuck.
 * Returns null when empty or invalid so unexpected values are never rendered into `href`.
 */
export function getYouTubeUrl(videoId?: string): string | null {
  const id = videoId?.trim();
  return id && YOUTUBE_ID_RE.test(id)
    ? `https://www.youtube.com/watch?v=${id}`
    : null;
}
