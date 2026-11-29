import type { Term, VarNames } from '../types';

export type TokenClass = 'sym' | 'str' | 'num' | 'bool' | 'nil' | 'var' | 'rvar' | 'punct' | 'op';

export interface Token {
  text: string;
  cls: TokenClass;
  /** Logic variable number, for cross-highlighting occurrences. */
  lvar?: number;
  /** The logic variable this token's value was substituted for, when walked. */
  from?: number;
  /** That variable's display name. */
  via?: string;
}

const SUBSCRIPTS = '₀₁₂₃₄₅₆₇₈₉';

export function subscript(n: number): string {
  return String(n).replace(/\d/g, (d) => SUBSCRIPTS[Number(d)]);
}

/** The display name of logic variable n: its source name when known (q, res₈), else #n. */
export function varLabel(n: number, names: VarNames): string {
  return names.get(n) ?? `#${n}`;
}

/** Tokens for a term other than a list. */
export function atomToken(t: Exclude<Term, { k: 'list' } | { k: 'walked' }>, names: VarNames): Token {
  switch (t.k) {
    case 'sym': return { text: t.v, cls: 'sym' };
    case 'str': return { text: JSON.stringify(t.v), cls: 'str' };
    case 'num': return { text: String(t.v), cls: 'num' };
    case 'bool': return { text: t.v ? '#t' : '#f', cls: 'bool' };
    case 'nil': return { text: '()', cls: 'nil' };
    case 'lvar': return { text: varLabel(t.v, names), cls: 'var', lvar: t.v };
    case 'pvar': return { text: t.v, cls: 'var' };
    case 'rvar': return { text: `_.${t.v}`, cls: 'rvar' };
  }
}

/** Single-line tokens for a term, printed the way miniKanren prints data. */
export function termTokens(t: Term, names: VarNames, out: Token[] = []): Token[] {
  if (t.k === 'walked') {
    const start = out.length;
    termTokens(t.term, names, out);
    const via = varLabel(t.from, names);
    for (let i = start; i < out.length; i++) {
      if (out[i].from === undefined) out[i] = { ...out[i], from: t.from, via };
    }
    return out;
  }
  if (t.k !== 'list') {
    out.push(atomToken(t, names));
    return out;
  }
  out.push({ text: '(', cls: 'punct' });
  t.items.forEach((item, i) => {
    if (i > 0) out.push({ text: ' ', cls: 'punct' });
    termTokens(item, names, out);
  });
  if (t.tail) {
    out.push({ text: ' . ', cls: 'punct' });
    termTokens(t.tail, names, out);
  }
  out.push({ text: ')', cls: 'punct' });
  return out;
}

export function termText(t: Term, names: VarNames): string {
  return termTokens(t, names).map((tok) => tok.text).join('');
}

const flatWidths = new WeakMap<VarNames, WeakMap<Term, number>>();

/** Width in characters of the single-line printing of a term. */
export function flatWidth(t: Term, names: VarNames): number {
  if (t.k === 'walked') return flatWidth(t.term, names);
  if (t.k !== 'list') return atomToken(t, names).text.length;
  let memo = flatWidths.get(names);
  if (!memo) flatWidths.set(names, (memo = new WeakMap()));
  let w = memo.get(t);
  if (w === undefined) {
    w = 2 + t.items.reduce((acc, item, i) => acc + flatWidth(item, names) + (i > 0 ? 1 : 0), 0);
    if (t.tail) w += 3 + flatWidth(t.tail, names);
    memo.set(t, w);
  }
  return w;
}

/** Truncate a token list to at most `max` characters, ending with an ellipsis. */
export function truncateTokens(tokens: Token[], max: number): Token[] {
  const out: Token[] = [];
  let used = 0;
  for (const tok of tokens) {
    if (used + tok.text.length > max) {
      const room = Math.max(0, max - used - 1);
      if (room > 0) out.push({ ...tok, text: tok.text.slice(0, room) });
      out.push({ text: '…', cls: 'punct' });
      return out;
    }
    out.push(tok);
    used += tok.text.length;
  }
  return out;
}

/** Logic variables occurring in a term. */
export function termVars(t: Term, acc: Set<number> = new Set()): Set<number> {
  if (t.k === 'lvar') acc.add(t.v);
  else if (t.k === 'walked') termVars(t.term, acc);
  else if (t.k === 'list') {
    t.items.forEach((i) => termVars(i, acc));
    if (t.tail) termVars(t.tail, acc);
  }
  return acc;
}

/**
 * Resolve a term through a substitution (walk*), producing a fully resolved
 * value. Lists whose tail resolves to a list are flattened.
 */
export function walkStar(t: Term, sub: Map<number, Term>, depth = 0): Term {
  if (depth > 10_000) return t;
  if (t.k === 'walked') return walkStar(t.term, sub, depth + 1);
  if (t.k === 'lvar') {
    const v = sub.get(t.v);
    return v ? walkStar(v, sub, depth + 1) : t;
  }
  if (t.k !== 'list') return t;
  const items = t.items.map((i) => walkStar(i, sub, depth + 1));
  if (!t.tail) return { k: 'list', items };
  const tail = walkStar(t.tail, sub, depth + 1);
  if (tail.k === 'nil') return { k: 'list', items };
  if (tail.k === 'list') return { k: 'list', items: [...items, ...tail.items], tail: tail.tail };
  return { k: 'list', items, tail };
}

/**
 * walkStar, keeping track of where values came from: each bound logic
 * variable becomes a `walked` term recording the variable. Items that a list
 * gains from its walked tail are marked as coming from the tail's variable.
 */
export function walkMarked(t: Term, sub: Map<number, Term>, seen: ReadonlySet<number> = new Set()): Term {
  if (t.k === 'walked') return walkMarked(t.term, sub, seen);
  if (t.k === 'lvar') {
    const v = sub.get(t.v);
    if (!v || seen.has(t.v)) return t;
    return { k: 'walked', from: t.v, term: walkMarked(v, sub, new Set([...seen, t.v])) };
  }
  if (t.k !== 'list') return t;
  const items = t.items.map((i) => walkMarked(i, sub, seen));
  if (!t.tail) return { k: 'list', items };
  const tail = walkMarked(t.tail, sub, seen);
  if (tail.k === 'walked' && tail.term.k === 'nil') return { k: 'list', items };
  if (tail.k === 'walked' && tail.term.k === 'list') {
    const from = tail.from;
    const more = tail.term.items.map((i): Term => (i.k === 'walked' ? i : { k: 'walked', from, term: i }));
    const rest = tail.term.tail && (tail.term.tail.k === 'walked' ? tail.term.tail : { k: 'walked' as const, from, term: tail.term.tail });
    return { k: 'list', items: [...items, ...more], ...(rest ? { tail: rest } : {}) };
  }
  if (tail.k === 'nil') return { k: 'list', items };
  if (tail.k === 'list') return { k: 'list', items: [...items, ...tail.items], ...(tail.tail ? { tail: tail.tail } : {}) };
  return { k: 'list', items, tail };
}

const subMaps = new WeakMap<object, Map<number, Term>>();

/** A state's substitution as a map from logic variable to value. */
export function subMap(state: { sub: [Term, Term][] }): Map<number, Term> {
  let m = subMaps.get(state);
  if (!m) {
    m = new Map();
    for (const [k, v] of state.sub) if (k.k === 'lvar') m.set(k.v, v);
    subMaps.set(state, m);
  }
  return m;
}
