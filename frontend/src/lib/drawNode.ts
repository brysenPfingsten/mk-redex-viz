import type { Selection } from 'd3';
import type { TreeNode, VarNames } from '../types';
import { nodeLabel } from './labels';
import { truncateTokens, type Token } from './terms';

export const LABEL_FONT = '13px "JetBrains Mono", "Fira Code", ui-monospace, SFMono-Regular, Menlo, monospace';
const MAX_LABEL_CHARS = 56;
const BOX_H = 30;
const PAD_X = 12;
const R = 20;
const DIAMOND = 25;

let ctx: CanvasRenderingContext2D | null = null;
const widthCache = new Map<string, number>();

/** Rendered width of `text` in the node label font. */
export function textWidth(text: string): number {
  let w = widthCache.get(text);
  if (w === undefined) {
    ctx ??= document.createElement('canvas').getContext('2d');
    if (ctx) ctx.font = LABEL_FONT;
    w = ctx ? ctx.measureText(text).width : text.length * 7.8;
    widthCache.set(text, w);
  }
  return w;
}

function labelTokens(node: TreeNode, names: VarNames, walk: boolean): Token[] | null {
  const label = nodeLabel(node, names, walk);
  return label && truncateTokens(label, MAX_LABEL_CHARS);
}

/** Width and height the node occupies, for layout. */
export function nodeSize(node: TreeNode, names: VarNames, walk = false): { w: number; h: number } {
  const label = labelTokens(node, names, walk);
  if (label) return { w: textWidth(label.map((t) => t.text).join('')) + 2 * PAD_X, h: BOX_H };
  if (['Conjunction', '<-+', '+->'].includes(node.type)) return { w: 2 * DIAMOND, h: 2 * DIAMOND };
  return { w: 2 * R, h: 2 * R };
}

const TYPE_CLASS: Record<TreeNode['type'], string> = {
  Empty: 'empty', Succeed: 'succeed', Fail: 'fail', Answer: 'answer', Delay: 'delay',
  '<-+': 'disj', '+->': 'disj', Conjunction: 'conj', Unify: 'goal', Disequality: 'goal',
  'Rel-Call': 'goal', 'Goal-Disj': 'goal-disj', 'Goal-Conj': 'goal-conj', Fresh: 'goal', Proceed: 'goal',
};

type G = Selection<SVGGElement, unknown, null, undefined>;

const diamondPoints = (s: number) => `0,${-s} ${s},0 0,${s} ${-s},0`;

function ringClass(node: TreeNode): string | null {
  if (node.partial) return node.hasAnswer ? 'ring ring-partial ring-partial-answer' : 'ring ring-partial';
  if (node.type === 'Proceed') return 'ring ring-proceed';
  if (node.state && node.type !== 'Answer') return 'ring ring-state';
  return null;
}

function shape(g: G, node: TreeNode, names: VarNames, cls: string, walk: boolean) {
  const label = labelTokens(node, names, walk);
  if (label) {
    const w = textWidth(label.map((t) => t.text).join('')) + 2 * PAD_X;
    return g.append('rect').attr('class', cls).attr('x', -w / 2).attr('y', -BOX_H / 2)
      .attr('width', w).attr('height', BOX_H).attr('rx', 6);
  }
  if (['Conjunction', '<-+', '+->'].includes(node.type)) {
    return g.append('polygon').attr('class', cls).attr('points', diamondPoints(DIAMOND));
  }
  return g.append('circle').attr('class', cls).attr('r', R);
}

function glyph(g: G, text: string, cls = '') {
  g.append('text').attr('class', `glyph ${cls}`).attr('text-anchor', 'middle').attr('dy', '0.35em').text(text);
}

function disjArrow(g: G, left: boolean) {
  const arm = DIAMOND * 0.3;
  const tip = left ? -arm : arm;
  const line = (x1: number, y1: number, x2: number, y2: number) =>
    g.append('line').attr('class', 'glyph-line').attr('x1', x1).attr('y1', y1).attr('x2', x2).attr('y2', y2);
  line(0, -arm, 0, arm);
  line(0, 0, -tip, 0);
  line(0, -arm, tip, 0);
  line(0, arm, tip, 0);
}

function clock(g: G) {
  const line = (x2: number, y2: number, cls: string) =>
    g.append('line').attr('class', cls).attr('x1', 0).attr('y1', 0).attr('x2', x2).attr('y2', y2);
  line(0, -R * 0.5, 'glyph-line thick');
  line(R * 0.55, -R * 0.55, 'glyph-line');
}

/**
 * Draw a node's shape, decorations and label into an (empty) group; with
 * `walk`, goals show their terms walked through their state.
 */
export function drawNode(g: G, node: TreeNode, names: VarNames, walk = false) {
  g.selectAll('*').remove();
  g.attr('data-type', node.type);
  const ring = ringClass(node);
  if (ring) shape(g, node, names, ring, walk);
  shape(g, node, names, `shape t-${TYPE_CLASS[node.type]}`, walk);

  const label = labelTokens(node, names, walk);
  if (label) {
    const text = g.append('text').attr('class', 'node-label').attr('text-anchor', 'middle').attr('dy', '0.35em');
    for (const tok of label) {
      const walked = tok.from !== undefined;
      const span = text.append('tspan').attr('class', `tok tok-${tok.cls}${walked ? ' tok-walked' : ''}`).text(tok.text);
      if (tok.lvar !== undefined || walked) span.attr('data-lvar', tok.lvar ?? tok.from!);
      if (walked) span.append('title').text(`${tok.via} ↦`);
    }
    return;
  }
  switch (node.type) {
    case 'Answer': glyph(g, '✓', 'on-dark'); break;
    case 'Succeed': glyph(g, '⊤', 'on-dark'); break;
    case 'Fail': glyph(g, '⊥', 'on-dark'); break;
    case 'Empty': glyph(g, '∅', 'dim'); break;
    case 'Goal-Conj': glyph(g, '∧', 'on-dark'); break;
    case 'Goal-Disj': glyph(g, '∨'); break;
    case 'Conjunction': glyph(g, '×', 'on-dark'); break;
    case '<-+': disjArrow(g, true); break;
    case '+->': disjArrow(g, false); break;
    case 'Delay': clock(g); break;
  }
}

/** Outline used to flash a node that the last step created or rewrote. */
export function drawPulse(g: G, node: TreeNode, names: VarNames, walk = false) {
  g.selectAll('.pulse').remove();
  shape(g, node, names, 'pulse', walk).lower();
}
