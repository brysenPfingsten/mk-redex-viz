import type { State, Term, TreeNode, VarNames } from '../types';
import { subMap, termTokens, walkMarked, type Token } from './terms';

const op = (text: string): Token => ({ text, cls: 'op' });
const punct = (text: string): Token => ({ text, cls: 'punct' });

function goalTokens(node: TreeNode, names: VarNames, state: State | undefined): Token[] | null {
  const sub = state && subMap(state);
  const term = (t: Term) => termTokens(sub ? walkMarked(t, sub) : t, names);
  switch (node.type) {
    case 'Unify':
    case 'Disequality':
      return [
        punct('('), op(node.type === 'Unify' ? '==' : '=/='), punct(' '),
        ...term(node.left), punct(' '), ...term(node.right), punct(')'),
      ];
    case 'Rel-Call':
      return [punct('('), op(node.rel), ...node.args.flatMap((a) => [punct(' '), ...term(a)]), punct(')')];
    case 'Fresh':
      return [punct('('), op('fresh'), punct(` (${node.vars.join(' ')}) …)`)];
    case 'Proceed':
      return goalTokens(node.goal, names, state);
    default:
      return null;
  }
}

/**
 * Source-like label for nodes drawn as text boxes; null for nodes drawn as
 * glyphs. With `walk`, a goal paired with a state shows its terms walked
 * through that state's substitution.
 */
export function nodeLabel(node: TreeNode, names: VarNames, walk = false): Token[] | null {
  return goalTokens(node, names, walk ? node.state : undefined);
}

/** Whether walking changes how the node's goal reads. */
export function walkChanges(node: TreeNode, names: VarNames): boolean {
  if (!node.state) return false;
  const text = (ts: Token[] | null) => ts?.map((t) => t.text).join('') ?? '';
  return text(nodeLabel(node, names, true)) !== text(nodeLabel(node, names));
}

const DESCRIPTIONS: Record<TreeNode['type'], string> = {
  Empty: 'Failed branch',
  Succeed: 'succeed',
  Fail: 'fail',
  Answer: 'Answer',
  Delay: 'Delayed search',
  '<-+': 'Disjunction, left active',
  '+->': 'Disjunction, right active',
  Conjunction: 'Conjunction',
  Unify: 'Unification',
  Disequality: 'Disequality',
  'Rel-Call': 'Relation call',
  'Goal-Disj': 'conde / disjunction',
  'Goal-Conj': 'Conjunction of goals',
  Fresh: 'fresh',
  Proceed: 'Relation call ready to expand',
};

export function nodeDescription(node: TreeNode): string {
  const base = DESCRIPTIONS[node.type];
  if (node.partial) return `${base} (${node.hasAnswer ? 'partial, has answer' : 'partial'})`;
  return base;
}
