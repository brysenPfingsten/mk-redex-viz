import { describe, expect, it } from 'vitest';
import type { Term, TreeNode } from '../types';
import { offsetToPosition } from './source';
import { parseTaggedText } from './tagged';
import { termText, truncateTokens, termTokens, walkStar } from './terms';
import { activePath, answerStates, applyPatches, learnNames, nodeId, originOf, sourceId } from './tree';

const names = new Map<number, string>([[0, 'q'], [3, 'a₃']]);
const sym = (v: string): Term => ({ k: 'sym', v });
const list = (items: Term[], tail?: Term): Term => ({ k: 'list', items, ...(tail ? { tail } : {}) });

describe('termText prints like miniKanren', () => {
  it('prints atoms', () => {
    expect(termText(sym('cat'), names)).toBe('cat');
    expect(termText({ k: 'str', v: 'hi "x"' }, names)).toBe('"hi \\"x\\""');
    expect(termText({ k: 'bool', v: false }, names)).toBe('#f');
    expect(termText({ k: 'num', v: '42' }, names)).toBe('42');
    expect(termText({ k: 'num', v: '-1/2' }, names)).toBe('-1/2');
    expect(termText({ k: 'num', v: '2+5i' }, names)).toBe('2+5i');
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
    expect(termText(list([list([{ k: 'num', v: '1' }]), { k: 'nil' }]), names)).toBe('((1) ())');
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
  const tree: TreeNode = { type: '<-+', id: 'd', children: [leaf('u1'), { type: 'Conjunction', id: 'c', children: [leaf('u2'), leaf('u3')] }] };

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
    const promoted: TreeNode = { type: 'Conjunction', id: 'c', children: [leaf('u2'), leaf('u3')] };
    const { tree: t2 } = applyPatches(tree, [{ path: [], node: promoted }]);
    expect(nodeId(t2)).toBe(nodeId(survivor));
  });

  it('keeps identities of rebuilt ancestors and of moved nodes', () => {
    const moved: TreeNode = { type: 'Conjunction', id: 'c', children: [leaf('u3'), leaf('u2')] };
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
    const t: TreeNode = { type: '+->', id: 'd', children: [{ type: 'Empty' }, goal] };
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

describe('node identity across rewrites', () => {
  const st = (id: string) => ({ id, sub: [], dis: [], trail: [], answer: { value: sym(id), diseqs: [] } });
  const unify = (id: string, v: number, state?: string): TreeNode => ({
    type: 'Unify', id, left: { k: 'lvar', v }, right: sym('x'), ...(state ? { state: st(state) } : {}),
  });
  const rewrite = (old: TreeNode, next: TreeNode) => applyPatches(old, [{ path: [], node: next }]);

  it('distributing a state over a disjunction keeps the disjunct goals', () => {
    const g1 = unify('u1', 0);
    const g2 = unify('u2', 0);
    const old: TreeNode = { type: 'Goal-Disj', id: 'd0', state: st('s'), children: [g1, g2] };
    const next: TreeNode = { type: '<-+', id: 'd', children: [unify('u1', 0, 's'), unify('u2', 0, 'g7')] };
    const { changed } = rewrite(old, next);
    expect(nodeId(next)).toBe(nodeId(old));
    expect(nodeId(next.children![0])).toBe(nodeId(g1));
    expect(nodeId(next.children![1])).toBe(nodeId(g2));
    expect(changed.has(nodeId(next.children![0]))).toBe(true);
  });

  it('a delay moves above the disjunction, which flips', () => {
    const a = unify('u1', 1, 's');
    const b = unify('u2', 2, 's');
    const delay: TreeNode = { type: 'Delay', children: [a] };
    const old: TreeNode = { type: '<-+', id: 'd', children: [delay, b] };
    const next: TreeNode = { type: 'Delay', children: [{ type: '+->', id: 'd', children: [unify('u1', 1, 's'), unify('u2', 2, 's')] }] };
    const { changed } = rewrite(old, next);
    expect(nodeId(next)).toBe(nodeId(delay));
    expect(nodeId(next.children![0])).toBe(nodeId(old));
    expect(nodeId(next.children![0].children![0])).toBe(nodeId(a));
    expect(nodeId(next.children![0].children![1])).toBe(nodeId(b));
    expect(changed.has(nodeId(a))).toBe(false);
  });

  it('reassociating disjunctions moves the inner one to the right', () => {
    const ans: TreeNode = { type: 'Succeed', state: st('s1') };
    const inner: TreeNode = { type: '<-+', id: 'd', children: [ans, unify('u1', 1, 's2')] };
    const old: TreeNode = { type: '<-+', id: 'd', children: [inner, unify('u2', 2, 's3')] };
    const next: TreeNode = {
      type: '<-+', id: 'd',
      children: [{ type: 'Succeed', state: st('s1') }, { type: '<-+', id: 'd', children: [unify('u1', 1, 's2'), unify('u2', 2, 's3')] }],
    };
    rewrite(old, next);
    expect(nodeId(next)).toBe(nodeId(old));
    expect(nodeId(next.children![1])).toBe(nodeId(inner));
    expect(nodeId(next.children![0])).toBe(nodeId(ans));
  });

  it('a duplicated goal keeps its identity once and the copy comes from it', () => {
    const g = unify('u5', 5);
    const old: TreeNode = { type: 'Conjunction', id: 'c', children: [{ type: '<-+', id: 'd', children: [{ type: 'Succeed', state: st('s') }, unify('u1', 1, 't')] }, g] };
    const next: TreeNode = {
      type: '<-+', id: 'd',
      children: [
        { type: 'Conjunction', id: 'c', children: [{ type: 'Succeed', state: st('s') }, unify('u5', 5)] },
        { type: 'Conjunction', id: 'c', children: [unify('u1', 1, 't'), unify('u5', 5)] },
      ],
    };
    rewrite(old, next);
    const copies = [next.children![0].children![1], next.children![1].children![1]];
    const kept = copies.filter((c) => nodeId(c) === nodeId(g));
    expect(kept).toHaveLength(1);
    const other = copies.find((c) => c !== kept[0])!;
    expect(originOf(other)).toBe(nodeId(g));
  });

  it('tells apart unfoldings of the same source goal by their terms', () => {
    const shallow = unify('u9', 3);
    const deep = unify('u9', 6);
    const old: TreeNode = { type: 'Conjunction', id: 'c', children: [{ type: 'Conjunction', id: 'c', children: [shallow, unify('u1', 1)] }, deep] };
    const next: TreeNode = { type: 'Conjunction', id: 'c', children: [unify('u9', 6), unify('u7', 7)] };
    rewrite(old, next);
    expect(nodeId(next.children![0])).toBe(nodeId(deep));
  });
});

describe('sourceId', () => {
  it('looks through Proceed to the relation call', () => {
    const call: TreeNode = { type: 'Rel-Call', id: 'r4', rel: 'appendo', args: [] };
    expect(sourceId({ type: 'Proceed', goal: call })).toBe('r4');
    expect(sourceId(call)).toBe('r4');
    expect(sourceId({ type: '<-+', id: 'd0', children: [] })).toBe('d0');
    expect(sourceId({ type: 'Conjunction', id: 'c2', children: [] })).toBe('c2');
    expect(sourceId({ type: 'Empty' })).toBe(null);
  });
});

describe('offsetToPosition', () => {
  it('maps server code-point offsets to editor lines and UTF-16 columns', () => {
    expect(offsetToPosition('(a)\n  (b)', 6)).toEqual({ line: 2, column: 3 });
    expect(offsetToPosition('(a)\r\n  (b)', 6)).toEqual({ line: 2, column: 3 });
    expect(offsetToPosition("'𝕏 (b)", 3)).toEqual({ line: 1, column: 5 });
  });
});
