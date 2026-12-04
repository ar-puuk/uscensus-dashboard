const CACHE = 'zds-v1'

/** Remove secrets from a URL so it can be used as a cache key or shown in a log. */
export function redact(url: string): string {
  const u = new URL(url)
  u.searchParams.delete('key')
  return u.toString()
}

/**
 * GET JSON with a browser cache (Cache Storage, keyed without the API key) and a few retries.
 * Public statistical releases do not change once published, so cached responses are reused across sessions.
 */
export async function getJson<T = unknown>(url: string, opts: { cache?: boolean; signal?: AbortSignal } = {}): Promise<T> {
  const useCache = opts.cache !== false && 'caches' in globalThis
  const key = redact(url)
  if (useCache) {
    const hit = await caches.open(CACHE).then((c) => c.match(key)).catch(() => undefined)
    if (hit) return hit.json() as Promise<T>
  }
  let lastErr: unknown
  for (let attempt = 0; attempt < 3; attempt++) {
    try {
      const res = await fetch(url, { signal: opts.signal })
      // The Census API answers a bad or missing key with a redirect to an HTML page.
      if (res.redirected && /(missing|invalid)_key/.test(res.url)) throw new KeyError(res.url.includes('missing') ? 'missing' : 'invalid')
      if (res.status === 204) return [] as T
      if (!res.ok) {
        const err = new Error(`HTTP ${res.status} from ${new URL(url).host}`)
        // Not found is an answer, not a hiccup: do not retry it.
        if (res.status === 404) throw Object.assign(err, { name: 'NotFound' })
        throw err
      }
      const text = await res.text()
      if (text.trimStart().startsWith('<')) {
        if (/key/i.test(text)) throw new KeyError('invalid')
        throw new Error(`Unexpected HTML from ${new URL(url).host}`)
      }
      const parsed = JSON.parse(text) as T
      // A table with a header and no rows is not kept: the Census API says "no data" with 204, so an empty table is
      // something passing (a proxy, a test double) and should be asked again next time.
      if (useCache && !(Array.isArray(parsed) && parsed.length <= 1)) {
        await caches
          .open(CACHE)
          .then((c) => c.put(key, new Response(text, { headers: { 'Content-Type': 'application/json' } })))
          .catch(() => {})
      }
      return parsed
    } catch (e) {
      // Network errors from a rejected key look like CORS failures; don't hammer the API retrying them.
      if (e instanceof KeyError || (e as Error).name === 'AbortError' || (e as Error).name === 'NotFound' || (e instanceof TypeError && /[?&]key=/.test(url))) throw e
      lastErr = e
      await new Promise((r) => setTimeout(r, 600 * (attempt + 1)))
    }
  }
  throw lastErr
}

export class KeyError extends Error {
  constructor(public kind: 'missing' | 'invalid') {
    super(kind === 'missing' ? 'A Census API key is required.' : 'The Census API key was not accepted.')
    this.name = 'KeyError'
  }
}

/** Run async tasks with limited parallelism. */
export async function pool<T, R>(items: T[], limit: number, fn: (item: T, i: number) => Promise<R>): Promise<R[]> {
  const out: R[] = new Array(items.length)
  let next = 0
  const workers = Array.from({ length: Math.min(limit, items.length) }, async () => {
    while (next < items.length) {
      const i = next++
      out[i] = await fn(items[i], i)
    }
  })
  await Promise.all(workers)
  return out
}

export const chunk = <T>(xs: T[], n: number): T[][] => Array.from({ length: Math.ceil(xs.length / n) }, (_, i) => xs.slice(i * n, i * n + n))
