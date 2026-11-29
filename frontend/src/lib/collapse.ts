import type { TreeNode } from '../types';
import { activePath, nodeId } from './tree';

/** What a collapsed subtree hides, for its badge. */
export interface Hidden {
  nodes: number;
  answers: number;
  delays: number;
}

/** Counts of what lies below `node` (excluding the node itself). */
export function hiddenStats(node: TreeNode): Hidden {
  const out: Hidden = { nodes: 0, answers: 0, delays: 0 };
  const visit = (n: TreeNode) => {
    out.nodes++;
    if (n.type === 'Answer' || (n.type === 'Succeed' && n.state)) out.answers++;
    if (n.type === 'Delay') out.delays++;
    n.children?.forEach(visit);
  };
  node.children?.forEach(visit);
  return out;
}

/** Whether any node of the subtree at `node` has an id in `ids`. */
export function subtreeHas(node: TreeNode, ids: ReadonlySet<number>): boolean {
  return ids.has(nodeId(node)) || (node.children ?? []).some((c) => subtreeHas(c, ids));
}

/** Levels below the search path at which focus mode starts collapsing. */
export const FOCUS_DEPTH = 3;
/** Smallest subtree (in nodes) worth collapsing. */
const MIN_SIZE = 3;

const SETTLED = new Set<TreeNode['type']>(['Answer', 'Succeed', 'Empty', 'Fail']);

/** Whether nothing in the subtree is left to reduce except behind a delay. */
function parked(n: TreeNode): boolean {
  if (n.type === 'Delay') return true;
  if (!SETTLED.has(n.type)) return false;
  return (n.children ?? []).every(parked);
}

/** How many consecutive steps a branch must qualify before focus mode folds it. */
export const FOCUS_STEPS = 4;
/** How much recent history focus mode replays to decide what stays folded. */
export const FOCUS_HISTORY = 12;

/**
 * The nodes that qualify for folding at one step: off the search path, with at
 * least MIN_SIZE nodes, unchanged this step, not containing a node in `keep` or
 * opened by hand (`expanded`), and parked behind delays or at least `depth`
 * levels from the path.
 */
function foldable(
  tree: TreeNode,
  changed: ReadonlySet<number>,
  keep: ReadonlySet<number>,
  expanded: ReadonlySet<number>,
): { strict: Set<number>; loose: Set<number> } {
  const onPath = new Set<TreeNode>([tree, ...activePath(tree).keys()]);
  const strict = new Set<number>();
  const loose = new Set<number>();
  const visit = (n: TreeNode, off: number) => {
    const id = nodeId(n);
    const candidate =
      !onPath.has(n) &&
      !!n.children?.length &&
      !expanded.has(id) &&
      hiddenStats(n).nodes >= MIN_SIZE - 1 &&
      !subtreeHas(n, changed) &&
      !subtreeHas(n, keep);
    if (candidate) {
      const isParked = parked(n);
      if (isParked || off >= FOCUS_DEPTH - 1) loose.add(id);
      if (isParked || off >= FOCUS_DEPTH) strict.add(id);
    }
    n.children?.forEach((c) => visit(c, onPath.has(c) ? 0 : off + 1));
  };
  visit(tree, 0);
  return { strict, loose };
}

/**
 * The nodes focus mode folds in the last of `history` (consecutive steps,
 * oldest first). A branch folds after qualifying FOCUS_STEPS steps in a row
 * and then stays folded while it remains a level further from the search path
 * than it needed to fold, so branches do not flicker as the tree reshapes; it
 * opens as soon as the search comes back to it.
 */
export function autoCollapse(
  history: readonly { tree: TreeNode; changed: ReadonlySet<number> }[],
  keep: ReadonlySet<number>,
  expanded: ReadonlySet<number>,
): Set<number> {
  if (history.length === 0) return new Set();
  const streak = new Map<number, number>();
  let folded = new Set<number>();
  for (const { tree, changed } of history) {
    const { strict, loose } = foldable(tree, changed, keep, expanded);
    for (const id of [...streak.keys()]) if (!strict.has(id)) streak.delete(id);
    for (const id of strict) streak.set(id, (streak.get(id) ?? 0) + 1);
    const next = new Set<number>();
    for (const [id, n] of streak) if (n >= FOCUS_STEPS) next.add(id);
    for (const id of folded) if (loose.has(id)) next.add(id);
    folded = next;
  }
  const out = new Set<number>();
  const visit = (n: TreeNode) => {
    if (folded.has(nodeId(n))) out.add(nodeId(n));
    else n.children?.forEach(visit);
  };
  visit(history[history.length - 1].tree);
  return out;
}

/** The branches to collapse so that only the path from the root to `target` stays open. */
export function focusOn(tree: TreeNode, target: number): { collapse: number[]; open: number[] } {
  const path: TreeNode[] = [];
  const find = (n: TreeNode): boolean => {
    path.push(n);
    if (nodeId(n) === target || (n.children ?? []).some(find)) return true;
    path.pop();
    return false;
  };
  if (!find(tree)) return { collapse: [], open: [] };
  const on = new Set(path);
  const collapse = path.flatMap((n) => (n.children ?? []).filter((c) => !on.has(c) && c.children?.length).map(nodeId));
  return { collapse, open: path.map(nodeId) };
}
