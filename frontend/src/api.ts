import type { CheckResponse, InitResponse, Model, StepResponse } from './types';

async function request<T>(method: 'GET' | 'POST', path: string, body?: unknown, signal?: AbortSignal): Promise<T> {
  const res = await fetch(`/api/${path}`, {
    method,
    headers: body === undefined ? undefined : { 'Content-Type': 'application/json' },
    body: body === undefined ? undefined : JSON.stringify(body),
    signal,
  });
  let data: unknown;
  try {
    data = await res.json();
  } catch {
    throw new Error(`The server sent an unreadable response (HTTP ${res.status}).`);
  }
  if (!res.ok) {
    const message = (data as { error?: string })?.error;
    throw new Error(message ?? `HTTP ${res.status}`);
  }
  return data as T;
}

export const api = {
  models: () => request<Model[]>('GET', 'models'),
  check: (text: string, signal?: AbortSignal) => request<CheckResponse>('POST', 'check', { text }, signal),
  init: (text: string) => request<InitResponse>('POST', 'init', { text }),
  step: (token: string, model: string, count: number, signal?: AbortSignal) =>
    request<StepResponse>('POST', 'step', { token, model, count }, signal),
};
