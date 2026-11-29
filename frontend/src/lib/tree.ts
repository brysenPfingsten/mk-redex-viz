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

function nodeKey(node: TreeNode): string {
  const goalId = 'id' in node ? node.id : '';
  return `${node.type}|${goalId}|${node.state?.id ?? ''}`;
}

function descendants(node: TreeNode, out: TreeNode[] = []): TreeNode[] {
  for (const c of node.children ?? []) {
    out.push(c);
    descendants(c, out);
  }
  return out;
}

/**
 * Give the nodes of `replacement` the identities of matching nodes in the
 * subtree it replaces, so goals that merely moved keep their identity.
 * Returns the ids that are genuinely new.
 */
function inheritIds(old: TreeNode, replacement: TreeNode, fresh: Set<number>) {
  const pool = new Map<string, TreeNode[]>();
  for (const d of descendants(old)) {
    const k = nodeKey(d);
    pool.set(k, [...(pool.get(k) ?? []), d]);
  }

  const self = old.type === replacement.type ? old : pool.get(nodeKey(replacement))?.shift();
  if (self) ids.set(replacement, nodeId(self));
  fresh.add(nodeId(replacement));

  for (const d of descendants(replacement)) {
    const match = pool.get(nodeKey(d))?.shift();
    if (match) ids.set(d, nodeId(match));
    else fresh.add(nodeId(d));
  }
}

function setAt(node: TreeNode, path: number[], replacement: TreeNode, fresh: Set<number>): TreeNode {
  if (path.length === 0) {
    inheritIds(node, replacement, fresh);
    return replacement;
  }
  const [i, ...rest] = path;
  const children = (node.children ?? []).slice();
  children[i] = setAt(children[i], rest, replacement, fresh);
  const copy = { ...node, children } as TreeNode;
  ids.set(copy, nodeId(node));
  return copy;
}

/** Apply a step's patches, sharing every untouched subtree with `tree`. */
export function applyPatches(tree: TreeNode, patches: Patch[]): { tree: TreeNode; changed: Set<number> } {
  const changed = new Set<number>();
  let out = tree;
  for (const p of patches) out = setAt(out, p.path, p.node, changed);
  return { tree: out, changed };
}

/** The states of the answers found so far, in order. */
export function answerStates(tree: TreeNode): State[] {
  const out: State[] = [];
  let node: TreeNode | undefined = tree;
  if (node.type === 'Succeed' && node.state) return [node.state];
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
