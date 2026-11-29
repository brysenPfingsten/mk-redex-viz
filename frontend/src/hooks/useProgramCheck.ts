import { useEffect, useState } from 'react';
import { api } from '../api';
import type { Problem } from '../lib/source';

const DELAY_MS = 350;

export type CheckStatus = { status: 'pending' } | { status: 'ok' } | { status: 'error'; problem: Problem };

/** Checks the program on the server once typing pauses, while `enabled`. */
export function useProgramCheck(text: string, enabled: boolean): CheckStatus {
  const [result, setResult] = useState<{ text: string; status: CheckStatus } | null>(null);

  useEffect(() => {
    if (!enabled) return;
    const ctrl = new AbortController();
    const t = setTimeout(() => {
      api.check(text, ctrl.signal).then(
        (r) => setResult({ text, status: r.ok ? { status: 'ok' } : { status: 'error', problem: { message: r.error, start: r.start, end: r.end } } }),
        () => {},
      );
    }, DELAY_MS);
    return () => {
      clearTimeout(t);
      ctrl.abort();
    };
  }, [text, enabled]);

  return result && result.text === text ? result.status : { status: 'pending' };
}
