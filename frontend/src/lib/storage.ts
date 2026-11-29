/** Read a remembered preference; storage may be unavailable. */
export function load<T>(key: string, fallback: T): T {
  try {
    const raw = localStorage.getItem(`mk-viz:${key}`);
    return raw === null ? fallback : (JSON.parse(raw) as T);
  } catch {
    return fallback;
  }
}

export function save(key: string, value: unknown) {
  try {
    localStorage.setItem(`mk-viz:${key}`, JSON.stringify(value));
  } catch {
    /* storage unavailable */
  }
}
