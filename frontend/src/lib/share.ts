/** What a shared link reproduces: a program, the semantics to run it under, and a step. */
export interface Shared {
  code: string;
  model: string;
  step?: number;
}

function toBase64Url(bytes: Uint8Array): string {
  let bin = '';
  for (const b of bytes) bin += String.fromCharCode(b);
  return btoa(bin).replace(/\+/g, '-').replace(/\//g, '_').replace(/=+$/, '');
}

function fromBase64Url(text: string): Uint8Array {
  const bin = atob(text.replace(/-/g, '+').replace(/_/g, '/'));
  return Uint8Array.from(bin, (c) => c.charCodeAt(0));
}

async function pipe(bytes: Uint8Array, stream: CompressionStream | DecompressionStream): Promise<Uint8Array> {
  const out = new Blob([bytes as BlobPart]).stream().pipeThrough(stream);
  return new Uint8Array(await new Response(out).arrayBuffer());
}

/** The URL fragment for a shared run, e.g. `#p=…&m=dmitry&s=37`. */
export async function shareHash({ code, model, step }: Shared): Promise<string> {
  const packed = await pipe(new TextEncoder().encode(code), new CompressionStream('deflate-raw'));
  const params = new URLSearchParams({ p: toBase64Url(packed), m: model });
  if (step !== undefined && step > 0) params.set('s', String(step));
  return `#${params}`;
}

/** The shared run in a URL fragment, or null if it has none or cannot be read. */
export async function readHash(hash: string): Promise<Shared | null> {
  const params = new URLSearchParams(hash.replace(/^#/, ''));
  const p = params.get('p');
  const model = params.get('m');
  if (!p || !model) return null;
  try {
    const code = new TextDecoder().decode(await pipe(fromBase64Url(p), new DecompressionStream('deflate-raw')));
    const step = Number(params.get('s'));
    return { code, model, ...(Number.isInteger(step) && step > 0 ? { step } : {}) };
  } catch {
    return null;
  }
}
