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
 *   5. otherwise, once nothing else claims it, the replaced root's identity
 *      goes to the replacement's root.
 * Everything not matched by (1) is recorded in `changed`.
 */
function matchIds(rewrites: Rewrite[], changed: Set<number>): Map<TreeNode, TreeNode> {
  const sources = new Map<TreeNode, TreeNode>();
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
    sources.set(to, from);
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
        sources.set(b, a);
        done.add(b);
        changed.add(nodeId(b));
      });
      continue;
    }
    const fam = FAMILY[node.type];
    const match =
      closest(byGoal.get(goalSig(node)), path, free) ??
      ('id' in node ? closest(bySource.get(`${node.type}|${node.id}`), path, free) : null) ??
      (fam ? closest(byFamily.get(fam), path, free) : null);
    if (match) take(match.node, node);
    else if (roots.has(node)) continue;
    changed.add(nodeId(node));
  }

  for (const [node, r] of roots) {
    if (done.has(node)) continue;
    if (!claimed.has(r.old)) take(r.old, node);
    changed.add(nodeId(node));
  }
  return sources;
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
  const owner = owners.get(node);
  if (owner !== undefined) owners.set(copy, owner);
  return copy;
}

/**
 * Apply a step's patches, sharing every untouched subtree with `tree`.
 * `expanded` lists the calls (see `callOf`) whose bodies this step expanded.
 */
export function applyPatches(
  tree: TreeNode,
  patches: Patch[],
): { tree: TreeNode; changed: Set<number>; expanded: number[] } {
  const changed = new Set<number>();
  const rewrites = patches.map((p) => ({ path: p.path, old: nodeAt(tree, p.path), replacement: p.node }));
  const sources = matchIds(rewrites, changed);
  const expanded = assignOwners(rewrites, sources);
  return { tree: patches.reduce((t, p) => setAt(t, p.path, p.node), tree), changed, expanded };
}

const owners = new WeakMap<TreeNode, number>();
const callParents = new Map<number, number | undefined>();
const callNodes = new Map<number, number>();
const callGoals = new Map<number, TreeNode>();
let nextCall = 1;

/** A relation call about to run: an unexpanded call with a state, or its delay. */
export function callNodeId(node: TreeNode): number | null {
  if (node.type === 'Proceed' || (node.type === 'Rel-Call' && node.state)) return nodeId(node);
  const inner = node.type === 'Delay' ? node.children?.[0] : undefined;
  return inner?.type === 'Proceed' ? nodeId(inner) : null;
}

function isExpansion(old: TreeNode, replacement: TreeNode): boolean {
  return (
    (old.type === 'Proceed' || (old.type === 'Rel-Call' && !!old.state)) &&
    replacement.type !== 'Delay' &&
    replacement.type !== 'Proceed' &&
    goalSig(replacement) !== goalSig(old)
  );
}

function assignOwners(rewrites: Rewrite[], sources: Map<TreeNode, TreeNode>): number[] {
  const expanded: number[] = [];
  for (const r of rewrites) {
    const outer = owners.get(r.old);
    let call: number | undefined;
    if (isExpansion(r.old, r.replacement)) {
      call = nextCall++;
      callParents.set(call, outer);
      callNodes.set(call, nodeId(r.old));
      callGoals.set(call, r.old.type === 'Proceed' ? r.old.goal : r.old);
      expanded.push(call);
    }
    const visit = (n: TreeNode) => {
      const src = sources.get(n);
      const owner = call ?? (src ? owners.get(src) : outer);
      if (owner === undefined) owners.delete(n);
      else owners.set(n, owner);
      n.children?.forEach(visit);
    };
    visit(r.replacement);
  }
  return expanded;
}

/** Where "step over" is headed: a call node not yet expanded, or an expanded call. */
export type CallTarget = { node: number; call: null } | { node: null; call: number };

/** Stepping over a call node runs that call; from any other node, it finishes the call it is in. */
export function stepOverTarget(node: TreeNode): CallTarget | null {
  const own = callNodeId(node);
  if (own !== null) return { node: own, call: null };
  const call = owners.get(node);
  return call === undefined ? null : { node: null, call };
}

/** The innermost relation call whose expansion produced `node`, if any. */
export function callOf(node: TreeNode): number | undefined {
  return owners.get(node);
}

/** The id (see `nodeId`) of the call node that `call` expanded. */
export function expandedNode(call: number): number | undefined {
  return callNodes.get(call);
}

/** The relation call goal that `call` expanded. */
export function callGoal(call: number): TreeNode | undefined {
  return callGoals.get(call);
}

/** Whether `node` came from `call`, directly or through calls nested in it. */
export function isWithin(node: TreeNode, call: number): boolean {
  for (let k = owners.get(node); k !== undefined; k = callParents.get(k)) if (k === call) return true;
  return false;
}

const SETTLED = new Set<TreeNode['type']>(['Answer', 'Succeed', 'Empty', 'Fail']);

/**
 * Whether `call` has nothing left to reduce: everything it produced is an
 * answer, success or failure, or (unless `toCompletion`) waits behind a delay.
 */
export function callSettled(tree: TreeNode, call: number, toCompletion: boolean): boolean {
  const busy = (n: TreeNode): boolean => {
    if (n.type === 'Delay' && !toCompletion) return false;
    if (n.type !== 'Delay' && !SETTLED.has(n.type) && isWithin(n, call)) return true;
    return (n.children ?? []).some(busy);
  };
  return !busy(tree);
}

/** The node with id `id` in `tree`, if present. */
export function findNode(tree: TreeNode, id: number): TreeNode | null {
  if (nodeId(tree) === id) return tree;
  for (const c of tree.children ?? []) {
    const hit = findNode(c, id);
    if (hit) return hit;
  }
  return null;
}

/** The states of the answers found so far, in order. */
export function answerStates(tree: TreeNode): State[] {
  const out: State[] = [];
  let node: TreeNode | undefined = tree;
  while (node && node.type === 'Answer') {
    if (node.state) out.push(node.state);
    node = node.children?.[0];
  }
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
