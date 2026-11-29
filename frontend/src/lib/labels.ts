import type { TreeNode, VarNames } from '../types';
import { termTokens, type Token } from './terms';

const op = (text: string): Token => ({ text, cls: 'op' });
const punct = (text: string): Token => ({ text, cls: 'punct' });

function goalTokens(node: TreeNode, names: VarNames): Token[] | null {
  switch (node.type) {
    case 'Unify':
    case 'Disequality':
      return [
        punct('('), op(node.type === 'Unify' ? '==' : '=/='), punct(' '),
        ...termTokens(node.left, names), punct(' '), ...termTokens(node.right, names), punct(')'),
      ];
    case 'Rel-Call':
      return [
        punct('('), op(node.rel),
        ...node.args.flatMap((a) => [punct(' '), ...termTokens(a, names)]),
        punct(')'),
      ];
    case 'Fresh':
      return [punct('('), op('fresh'), punct(` (${node.vars.join(' ')}) …)`)];
    case 'Proceed':
      return goalTokens(node.goal, names);
    default:
      return null;
  }
}

/** Source-like label for nodes drawn as text boxes; null for nodes drawn as glyphs. */
export function nodeLabel(node: TreeNode, names: VarNames): Token[] | null {
  return goalTokens(node, names);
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
