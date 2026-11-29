import type { Patch, State, TreeNode, VarNames } from '../types';
import { subscript } from './terms';

const ids = new WeakMap<TreeNode, number>();
let nextId = 1;

/** A stable identity for a node, preserved across steps when the node survives. */
export function nodeId(node: TreeNode): number {
  let id = ids.get(node);
  if (id === undefined) ids.set(node, (id = nextId++));
  return id;
}

/** The id of the source-program goal a node stands for, looking through `Proceed`. */
export function sourceId(node: TreeNode): string | null {
  if (node.type === 'Proceed') return sourceId(node.goal);
  return 'id' in node ? node.id : null;
}

const origins = new WeakMap<TreeNode, number>();

/** For a node that copies an existing one, the id of the node it was copied from. */
export function originOf(node: TreeNode): number | undefined {
  return origins.get(node);
}

function canonical(v: unknown, drop: ReadonlySet<string>): string {
  if (Array.isArray(v)) return `[${v.map((x) => canonical(x, drop)).join(',')}]`;
  if (v && typeof v === 'object') {
    const keys = Object.keys(v).filter((k) => !drop.has(k)).sort();
    return `{${keys.map((k) => `${k}:${canonical((v as Record<string, unknown>)[k], EMPTY)}`).join(',')}}`;
  }
  return JSON.stringify(v);
}

function hash(str: string): string {
  let h1 = 0xdeadbeef;
  let h2 = 0x41c6ce57;
  for (let i = 0; i < str.length; i++) {
    const c = str.charCodeAt(i);
    h1 = Math.imul(h1 ^ c, 2654435761);
    h2 = Math.imul(h2 ^ c, 1597334677);
  }
  h1 = Math.imul(h1 ^ (h1 >>> 16), 2246822507) ^ Math.imul(h2 ^ (h2 >>> 13), 3266489909);
  h2 = Math.imul(h2 ^ (h2 >>> 16), 2246822507) ^ Math.imul(h1 ^ (h1 >>> 13), 3266489909);
  return (h2 >>> 0).toString(36) + (h1 >>> 0).toString(36);
}

const EMPTY = new Set<string>();
const NO_CHILDREN = new Set(['children']);
const GOAL_ONLY = new Set(['children', 'state', 'binds', 'partial', 'hasAnswer']);
const sigs = new WeakMap<TreeNode, string>();
const goalSigs = new WeakMap<TreeNode, string>();

/** Hash of a node's whole subtree. */
function sig(n: TreeNode): string {
  let s = sigs.get(n);
  if (s === undefined) {
    s = hash(canonical(n, NO_CHILDREN) + '|' + (n.children ?? []).map(sig).join(','));
    sigs.set(n, s);
  }
  return s;
}

/** Hash of a node's goal, ignoring the state it is paired with. */
function goalSig(n: TreeNode): string {
  if (n.type === 'Proceed') return goalSig(n.goal);
  let s = goalSigs.get(n);
  if (s === undefined) {
    s = hash(canonical(n, GOAL_ONLY) + '|' + (n.children ?? []).map(sig).join(','));
    goalSigs.set(n, s);
  }
  return s;
}

const FAMILY: Partial<Record<TreeNode['type'], string>> = {
  '<-+': 'disj', '+->': 'disj', Conjunction: 'conj', Delay: 'delay', Answer: 'answer', Succeed: 'answer',
};

interface Entry {
  node: TreeNode;
  path: number[];
}

function entries(root: TreeNode, base: number[] = []): Entry[] {
  const out: Entry[] = [{ node: root, path: base }];
  for (let i = 0; i < out.length; i++) {
    out[i].node.children?.forEach((c, j) => out.push({ node: c, path: [...out[i].path, j] }));
  }
  return out;
}

function distance(a: number[], b: number[]): number {
  let common = 0;
  while (common < a.length && common < b.length && a[common] === b[common]) common++;
  return a.length + b.length - 2 * common;
}

function closest(cands: Entry[] | undefined, path: number[], ok: (e: Entry) => boolean = () => true): Entry | null {
  let best: Entry | null = null;
  for (const c of cands ?? []) {
    if (ok(c) && (!best || distance(c.path, path) < distance(best.path, path))) best = c;
  }
  return best;
}

function pairwise(a: TreeNode, b: TreeNode, f: (a: TreeNode, b: TreeNode) => void) {
  f(a, b);
  b.children?.forEach((c, i) => a.children?.[i] && pairwise(a.children[i], c, f));
}

function group(es: Entry[], key: (n: TreeNode) => string | undefined): Map<string, Entry[]> {
  const m = new Map<string, Entry[]>();
  for (const e of es) {
    const k = key(e.node);
    if (k !== undefined) m.set(k, [...(m.get(k) ?? []), e]);
  }
  return m;
}

interface Rewrite {
  path: number[];
  old: TreeNode;
  replacement: TreeNode;
}

/**
 * Work out which nodes of the replacements are nodes of the subtrees they
 * replace that moved (possibly between patches) or changed, and give them the
 * old identities:
 *   1. identical subtrees (a second copy animates out from the original),
 *   2. the same goal now paired with a different state,
 *   3. the same source goal with new contents (e.g. after substituting
 *      fresh variables), nearest first so recursive unfoldings stay apart,
 *   4. rebuilt disjunction/conjunction/delay/answer nodes, by kind,
 *   5. otherwise the replacement's root takes the old root's place.
 * Everything not matched by (1) is recorded in `changed`.
 */
function matchIds(rewrites: Rewrite[], changed: Set<number>) {
  const olds = rewrites.flatMap((r) => entries(r.old, r.path));
  const roots = new Map(rewrites.map((r) => [r.replacement, r]));
  const bySig = group(olds, sig);
  const byGoal = group(olds, goalSig);
  const bySource = group(olds, (n) => ('id' in n ? `${n.type}|${n.id}` : undefined));
  const byFamily = group(olds, (n) => FAMILY[n.type]);
  const claimed = new Set<TreeNode>();
  const done = new Set<TreeNode>();
  const free = (e: Entry) => !claimed.has(e.node);
  const take = (from: TreeNode, to: TreeNode) => {
    ids.set(to, nodeId(from));
    claimed.add(from);
    done.add(to);
  };

  const news = rewrites.flatMap((r) => entries(r.replacement, r.path));
  for (const { node, path } of news) {
    if (done.has(node)) continue;
    const same = closest(bySig.get(sig(node)), path, free);
    if (same) pairwise(same.node, node, take);
  }

  for (const { node, path } of news) {
    if (done.has(node)) continue;
    const copied = closest(bySig.get(sig(node)), path);
    if (copied) {
      pairwise(copied.node, node, (a, b) => {
        origins.set(b, nodeId(a));
        done.add(b);
        changed.add(nodeId(b));
      });
      continue;
    }
    const fam = FAMILY[node.type];
    const match =
      closest(byGoal.get(goalSig(node)), path, free) ??
      ('id' in node ? closest(bySource.get(`${node.type}|${node.id}`), path, free) : null) ??
      (fam ? closest(byFamily.get(fam), path, free) : null) ??
      ((r) => (r && !claimed.has(r.old) ? { node: r.old, path: r.path } : null))(roots.get(node));
    if (match) take(match.node, node);
    changed.add(nodeId(node));
  }
}

function nodeAt(node: TreeNode, path: number[]): TreeNode {
  return path.reduce((n, i) => n.children![i], node);
}

function setAt(node: TreeNode, path: number[], replacement: TreeNode): TreeNode {
  if (path.length === 0) return replacement;
  const [i, ...rest] = path;
  const children = (node.children ?? []).slice();
  children[i] = setAt(children[i], rest, replacement);
  const copy = { ...node, children } as TreeNode;
  ids.set(copy, nodeId(node));
  return copy;
}

/** Apply a step's patches, sharing every untouched subtree with `tree`. */
export function applyPatches(tree: TreeNode, patches: Patch[]): { tree: TreeNode; changed: Set<number> } {
  const changed = new Set<number>();
  matchIds(patches.map((p) => ({ path: p.path, old: nodeAt(tree, p.path), replacement: p.node })), changed);
  return { tree: patches.reduce((t, p) => setAt(t, p.path, p.node), tree), changed };
}

/**
 * The states of the answers found so far, in order. A bare success at the end
 * of the answer stream is the last answer of a finished run.
 */
export function answerStates(tree: TreeNode): State[] {
  const out: State[] = [];
  let node: TreeNode | undefined = tree;
  if (node.type === 'Succeed' && node.state) return [node.state];
  while (node && node.type === 'Answer') {
    if (node.state) out.push(node.state);
    node = node.children?.[0];
  }
  if (node?.type === 'Succeed' && node.state) out.push(node.state);
  return out;
}

/** Learn variable names from every `fresh` node in `tree` that binds variables. */
export function learnNames(tree: TreeNode, names: VarNames, queryVars: string[]): VarNames {
  let out: Map<number, string> | null = null;
  const visit = (n: TreeNode) => {
    if (n.type === 'Fresh' && n.binds) {
      for (const [v, name] of n.binds) {
        if (names.has(v) || out?.has(v)) continue;
        out ??= new Map(names);
        out.set(v, v < queryVars.length ? queryVars[v] : `${name}${subscript(v)}`);
      }
    }
    n.children?.forEach(visit);
  };
  visit(tree);
  return out ?? names;
}

const ACTIVE_INDEX: Partial<Record<TreeNode['type'], number>> = { Conjunction: 0, '<-+': 0, '+->': 1 };
const TERMINAL_1 = new Set(['Answer', 'Succeed', 'Empty', 'Delay']);
const TERMINAL_2 = new Set(['Answer', 'Succeed']);

function activeChild(n: TreeNode | null | undefined): TreeNode | null {
  if (!n) return null;
  const i = ACTIVE_INDEX[n.type];
  return i === undefined ? null : n.children?.[i] ?? null;
}

function stopsHere(node: TreeNode): boolean {
  if (node.state && node.type !== 'Answer') return true;
  const d1 = activeChild(node);
  if ((node.type === '<-+' || node.type === '+->') && d1?.type === 'Conjunction') return false;
  if (d1 && TERMINAL_1.has(d1.type)) return true;
  const d2 = activeChild(d1);
  return !!(d2 && TERMINAL_2.has(d2.type));
}

export type LinkKind = 'disj' | 'conj' | 'answer';

/** The path the next reduction will follow, as child -> kind of the link into it. */
export function activePath(tree: TreeNode): Map<TreeNode, LinkKind> {
  const out = new Map<TreeNode, LinkKind>();
  let node: TreeNode | undefined = tree;
  while (node && !stopsHere(node) && !node.partial) {
    const c: TreeNode[] = node.children ?? [];
    const [next, kind]: [TreeNode | undefined, LinkKind] =
      node.type === '<-+' ? [c[0], 'disj']
      : node.type === '+->' ? [c[1], 'disj']
      : node.type === 'Conjunction' ? [c[0], 'conj']
      : node.type === 'Answer' ? [c[0], 'answer']
      : [undefined, 'disj'];
    if (next) out.set(next, kind);
    node = next;
  }
  return out;
}
