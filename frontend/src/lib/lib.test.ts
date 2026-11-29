import { describe, expect, it } from 'vitest';
import type { Term, TreeNode } from '../types';
import { parseTaggedText } from './tagged';
import { termText, truncateTokens, termTokens, walkStar } from './terms';
import { activePath, answerStates, applyPatches, learnNames, nodeId } from './tree';

const names = new Map<number, string>([[0, 'q'], [3, 'a₃']]);
const sym = (v: string): Term => ({ k: 'sym', v });
const list = (items: Term[], tail?: Term): Term => ({ k: 'list', items, ...(tail ? { tail } : {}) });

describe('termText prints like miniKanren', () => {
  it('prints atoms', () => {
    expect(termText(sym('cat'), names)).toBe('cat');
    expect(termText({ k: 'str', v: 'hi "x"' }, names)).toBe('"hi \\"x\\""');
    expect(termText({ k: 'bool', v: false }, names)).toBe('#f');
    expect(termText({ k: 'num', v: 42 }, names)).toBe('42');
    expect(termText({ k: 'nil' }, names)).toBe('()');
    expect(termText({ k: 'rvar', v: 1 }, names)).toBe('_.1');
  });
  it('names logic variables', () => {
    expect(termText({ k: 'lvar', v: 0 }, names)).toBe('q');
    expect(termText({ k: 'lvar', v: 3 }, names)).toBe('a₃');
    expect(termText({ k: 'lvar', v: 9 }, names)).toBe('#9');
  });
  it('prints proper and improper lists', () => {
    expect(termText(list([sym('a'), sym('b')]), names)).toBe('(a b)');
    expect(termText(list([sym('a')], { k: 'rvar', v: 0 }), names)).toBe('(a . _.0)');
    expect(termText(list([list([{ k: 'num', v: 1 }]), { k: 'nil' }]), names)).toBe('((1) ())');
  });
  it('truncates', () => {
    const toks = truncateTokens(termTokens(list([sym('alpha'), sym('beta')]), names), 8);
    expect(toks.map((t) => t.text).join('')).toBe('(alpha …');
  });
});

describe('walkStar', () => {
  it('resolves and flattens list tails', () => {
    const sub = new Map<number, Term>([
      [0, list([sym('a')], { k: 'lvar', v: 1 })],
      [1, list([sym('b')], { k: 'lvar', v: 2 })],
      [2, { k: 'nil' }],
    ]);
    expect(termText(walkStar({ k: 'lvar', v: 0 }, sub), names)).toBe('(a b)');
  });
  it('keeps unresolved tails', () => {
    const sub = new Map<number, Term>([[0, list([sym('a')], { k: 'lvar', v: 5 })]]);
    expect(termText(walkStar({ k: 'lvar', v: 0 }, sub), names)).toBe('(a . #5)');
  });
});

describe('applyPatches', () => {
  const leaf = (id: string): TreeNode => ({ type: 'Unify', id, left: sym('x'), right: sym('y') });
  const tree: TreeNode = { type: '<-+', children: [leaf('u1'), { type: 'Conjunction', children: [leaf('u2'), leaf('u3')] }] };

  it('replaces the subtree at a path and shares the rest', () => {
    const repl = leaf('u9');
    const { tree: t2, changed } = applyPatches(tree, [{ path: [1, 0], node: repl }]);
    expect(t2.children![1].children![0]).toBe(repl);
    expect(t2.children![0]).toBe(tree.children![0]);
    expect(t2.children![1].children![1]).toBe(tree.children![1].children![1]);
    expect(tree.children![1].children![0]).not.toBe(repl);
    expect(changed.has(nodeId(repl))).toBe(true);
  });

  it('keeps the identity of a subtree promoted by pruning its parent', () => {
    const survivor = tree.children![1];
    const promoted: TreeNode = { type: 'Conjunction', children: [leaf('u2'), leaf('u3')] };
    const { tree: t2 } = applyPatches(tree, [{ path: [], node: promoted }]);
    expect(nodeId(t2)).toBe(nodeId(survivor));
  });

  it('keeps identities of rebuilt ancestors and of moved nodes', () => {
    const moved: TreeNode = { type: 'Conjunction', children: [leaf('u3'), leaf('u2')] };
    const { tree: t2 } = applyPatches(tree, [{ path: [1], node: moved }]);
    expect(nodeId(t2)).toBe(nodeId(tree));
    expect(nodeId(t2.children![1])).toBe(nodeId(tree.children![1]));
    expect(nodeId(moved.children![0])).toBe(nodeId(tree.children![1].children![1]));
    expect(nodeId(moved.children![1])).toBe(nodeId(tree.children![1].children![0]));
  });
});

describe('tree helpers', () => {
  const state = (id: string) => ({ id, sub: [], dis: [], trail: [], answer: { value: sym(id), diseqs: [] } });

  it('collects answers from the answer stream', () => {
    const t: TreeNode = {
      type: 'Answer', state: state('s1'),
      children: [{ type: 'Answer', state: state('s2'), children: [{ type: 'Empty' }] }],
    };
    expect(answerStates(t).map((s) => s.id)).toEqual(['s1', 's2']);
  });

  it('learns names from fresh nodes, keeping query names plain', () => {
    const t: TreeNode = {
      type: 'Fresh', id: 'f0', vars: ['q'], binds: [[0, 'q']],
      children: [{ type: 'Fresh', id: 'f1', vars: ['a', 'd'], binds: [[1, 'a'], [2, 'd']] }],
    };
    const learned = learnNames(t, new Map(), ['q']);
    expect([...learned.entries()]).toEqual([[0, 'q'], [1, 'a₁'], [2, 'd₂']]);
    expect(learnNames(t, learned, ['q'])).toBe(learned);
  });

  it('follows the active disjunct', () => {
    const goal: TreeNode = { type: 'Unify', id: 'u', left: sym('a'), right: sym('b'), state: state('s') };
    const t: TreeNode = { type: '+->', children: [{ type: 'Empty' }, goal] };
    expect(activePath(t).get(goal)).toBe('disj');
  });
});

describe('parseTaggedText', () => {
  it('strips tags and records nested segments', () => {
    const { plain, segments } = parseTaggedText('[[f0]](run* (q) [[u1]](== q 1)[[/u1]])[[/f0]]');
    expect(plain).toBe('(run* (q) (== q 1))');
    expect(segments).toEqual([
      { id: 'u1', start: 10, end: 18 },
      { id: 'f0', start: 0, end: 19 },
    ]);
  });
});
