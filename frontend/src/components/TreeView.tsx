import * as d3 from 'd3';
import { forwardRef, useEffect, useImperativeHandle, useRef, useState } from 'react';
import { hiddenStats, subtreeHas } from '../lib/collapse';
import { drawNode, drawPulse, nodeSize, textWidth } from '../lib/drawNode';
import { treeSvg } from '../lib/exportSvg';
import { nodeLabel } from '../lib/labels';
import { truncateTokens } from '../lib/terms';
import { activePath, callGoal, callOf, isWithin, nodeId, originOf, sourceId } from '../lib/tree';
import type { TreeNode, VarNames } from '../types';
import { NodeTitle } from './NodeTitle';
import { TermView } from './TermView';

const LEVEL = 86;
const SIBLING_GAP = 22;
const COUSIN_GAP = 46;

type PNode = d3.HierarchyPointNode<TreeNode>;
type Point = { x: number; y: number };
type Drawn = SVGGElement & { __drawn?: TreeNode; __names?: VarNames; __extra?: string; __walk?: boolean };

const BADGE_H = 20;
const BADGE_GAP = 8;
const CALL_LABEL_CHARS = 28;

/** Draw a node's collapse toggle, or the badge summarizing its collapsed subtree. */
function drawFold(
  g: d3.Selection<SVGGElement, unknown, null, undefined>,
  node: TreeNode,
  extra: string,
  onToggle: { current: (node: TreeNode) => void },
  walk: boolean,
) {
  if (!extra) return;
  const below = nodeSize(node, new Map(), walk).h / 2;
  const toggle = (e: MouseEvent) => {
    e.stopPropagation();
    onToggle.current(node);
  };
  if (extra === 'toggle') {
    const b = g.append('g').attr('class', 'fold-toggle').attr('transform', `translate(0,${below + 9})`).on('click', toggle);
    b.append('circle').attr('r', 8);
    b.append('text').attr('text-anchor', 'middle').attr('dy', '0.35em').text('▾');
    return;
  }
  const w = textWidth(extra) + 16;
  const b = g.append('g').attr('class', 'fold-badge').attr('transform', `translate(0,${below + BADGE_GAP + BADGE_H / 2})`).on('click', toggle);
  b.append('rect').attr('x', -w / 2).attr('y', -BADGE_H / 2).attr('width', w).attr('height', BADGE_H).attr('rx', BADGE_H / 2);
  b.append('text').attr('text-anchor', 'middle').attr('dy', '0.35em').text(extra);
}

export interface TreeViewHandle {
  fit(): void;
  /** The tree as a standalone SVG document. */
  exportSvg(): string | null;
}

interface Props {
  tree: TreeNode;
  changed: Set<number>;
  names: VarNames;
  queryVars: string[];
  selectedId: number | null;
  goalHighlight: string | null;
  /** The relation call to set off from the rest of the tree, if any. */
  regionCall: number | undefined;
  /** Ids of the nodes whose subtrees are collapsed. */
  collapsed: ReadonlySet<number>;
  onToggle: (node: TreeNode) => void;
  /** Show goals with their terms walked through their state. */
  walk: boolean;
  onSelect: (node: TreeNode | null) => void;
  animMs: number;
  follow: boolean;
  /** Changing this fits the next tree to the view. */
  fitKey: number;
}

/** The search tree, drawn with d3 and animated between steps. */
export const TreeView = forwardRef<TreeViewHandle, Props>(function TreeView(
  {
    tree, changed, names, queryVars, selectedId, goalHighlight, regionCall, collapsed, onToggle, walk, onSelect, animMs,
    follow, fitKey,
  },
  ref,
) {
  const svgRef = useRef<SVGSVGElement>(null);
  const viewportRef = useRef<SVGGElement>(null);
  const zoomRef = useRef<d3.ZoomBehavior<SVGSVGElement, unknown> | null>(null);
  const positions = useRef(new Map<number, Point>());
  const bounds = useRef({ x0: 0, x1: 0, y0: 0, y1: 0 });
  /** The node the pointer last moved onto; nodes sliding under a still pointer don't count. */
  const pointed = useRef<number | null>(null);
  const lastFit = useRef(-1);
  const onSelectRef = useRef(onSelect);
  onSelectRef.current = onSelect;
  const onToggleRef = useRef(onToggle);
  onToggleRef.current = onToggle;
  const [hover, setHover] = useState<{ node: TreeNode; x: number; y: number } | null>(null);

  const fit = (duration = animMs) => {
    const svg = svgRef.current;
    const zoom = zoomRef.current;
    if (!svg || !zoom) return;
    const { width, height } = svg.getBoundingClientRect();
    const b = bounds.current;
    const bw = Math.max(1, b.x1 - b.x0);
    const bh = Math.max(1, b.y1 - b.y0);
    const k = Math.min(1.1, (width - 48) / bw, (height - 48) / bh);
    const t = d3.zoomIdentity
      .translate(width / 2, 24)
      .scale(k)
      .translate(-(b.x0 + b.x1) / 2, -b.y0);
    d3.select(svg).transition().duration(duration).call(zoom.transform, t);
  };

  const fitRef = useRef(fit);
  fitRef.current = fit;
  useImperativeHandle(ref, () => ({
    fit: () => fitRef.current(),
    exportSvg: () => {
      const svg = svgRef.current;
      const content = viewportRef.current;
      if (!svg || !content) return null;
      const bg = getComputedStyle(svg.parentElement ?? svg).backgroundColor;
      return treeSvg(content, bounds.current, bg && bg !== 'rgba(0, 0, 0, 0)' ? bg : getComputedStyle(document.body).backgroundColor);
    },
  }));

  useEffect(() => {
    const svg = d3.select(svgRef.current!);
    const zoom = d3
      .zoom<SVGSVGElement, unknown>()
      .scaleExtent([0.05, 3])
      .on('zoom', (e) => d3.select(viewportRef.current).attr('transform', e.transform.toString()));
    zoomRef.current = zoom;
    svg.call(zoom).on('dblclick.zoom', null);
    svg
      .on('pointermove.fold', (e: PointerEvent) => {
        const g = (e.target as Element).closest?.('g.node');
        const d = g ? (d3.select(g).datum() as PNode) : null;
        const id = d ? nodeId(d.data) : null;
        if (id === pointed.current) return;
        pointed.current = id;
        d3.select(viewportRef.current).selectAll<SVGGElement, PNode>('g.node').classed('pointed', (n) => nodeId(n.data) === id);
      })
      .on('pointerleave.fold', () => {
        pointed.current = null;
        d3.select(viewportRef.current).selectAll('g.node').classed('pointed', false);
      });
  }, []);

  useEffect(() => {
    const viewport = d3.select(viewportRef.current!);
    const linkLayer = viewport.select<SVGGElement>('g.links');
    const nodeLayer = viewport.select<SVGGElement>('g.nodes');

    const folded = (n: TreeNode) => !!n.children?.length && collapsed.has(nodeId(n));
    const parents = new Map<TreeNode, TreeNode>();
    const present = new Set<number>();
    const index = (n: TreeNode) => {
      present.add(nodeId(n));
      n.children?.forEach((c) => {
        parents.set(c, n);
        index(c);
      });
    };
    index(tree);

    const badges = new Map<TreeNode, string>();
    const badgeOf = (n: TreeNode): string => {
      let b = badges.get(n);
      if (b === undefined) {
        const h = hiddenStats(n);
        const parts = [`▸ ${h.nodes} node${h.nodes === 1 ? '' : 's'}`];
        if (h.answers) parts.push(`${h.answers} ✓`);
        if (h.delays) parts.push(`${h.delays} delayed`);
        const call = callOf(n);
        const parent = parents.get(n);
        const goal = call !== undefined && !(parent && isWithin(parent, call)) ? callGoal(call) : undefined;
        const label = goal && nodeLabel(goal, names);
        const callText = label ? truncateTokens(label, CALL_LABEL_CHARS).map((tk) => tk.text).join('') + '  ' : '';
        badges.set(n, (b = callText + parts.join(', ')));
      }
      return b;
    };

    const sizes = new Map<TreeNode, { w: number; h: number }>();
    const sizeOf = (n: TreeNode) => {
      let s = sizes.get(n);
      if (!s) {
        s = nodeSize(n, names, walk);
        if (folded(n)) s = { w: Math.max(s.w, textWidth(badgeOf(n)) + 20), h: s.h + 2 * (BADGE_GAP + BADGE_H) };
        sizes.set(n, s);
      }
      return s;
    };
    const root = d3
      .tree<TreeNode>()
      .nodeSize([1, LEVEL])
      .separation((a, b) => (sizeOf(a.data).w + sizeOf(b.data).w) / 2 + (a.parent === b.parent ? SIBLING_GAP : COUSIN_GAP))(
        d3.hierarchy(tree, (n) => (folded(n) ? undefined : n.children)),
      );

    const nodes = root.descendants();
    const old = positions.current;
    const next = new Map<number, Point>();
    for (const d of nodes) next.set(nodeId(d.data), { x: d.x, y: d.y });
    const into = (d: PNode): Point => {
      for (let p = d.parent; p; p = p.parent) {
        const at = next.get(nodeId(p.data));
        if (at) return at;
      }
      return { x: d.x, y: d.y };
    };
    const hiddenNow = (d: PNode) => present.has(nodeId(d.data)) && !next.has(nodeId(d.data));
    const pulsing = new Set(changed);
    for (const d of nodes) {
      if (folded(d.data) && d.data.children!.some((c) => subtreeHas(c, changed))) pulsing.add(nodeId(d.data));
    }
    const origin = (d: PNode): Point => {
      const copiedFrom = originOf(d.data);
      const from = copiedFrom !== undefined ? old.get(copiedFrom) : undefined;
      if (from) return from;
      for (let p: PNode | null = d; p; p = p.parent) {
        const at = old.get(nodeId(p.data));
        if (at) return at;
      }
      return { x: d.x, y: d.y };
    };

    bounds.current = {
      x0: d3.min(nodes, (d) => d.x - sizeOf(d.data).w / 2) ?? 0,
      x1: d3.max(nodes, (d) => d.x + sizeOf(d.data).w / 2) ?? 0,
      y0: d3.min(nodes, (d) => d.y - sizeOf(d.data).h / 2) ?? 0,
      y1: d3.max(nodes, (d) => d.y + sizeOf(d.data).h / 2) ?? 0,
    };

    const t = d3.transition().duration(animMs).ease(d3.easeCubicOut);
    const gone = d3.transition().duration(animMs * 0.35).ease(d3.easeLinear);
    const active = activePath(tree);
    const link = d3.linkVertical<unknown, Point>().x((p) => p.x).y((p) => p.y);
    const linkPath = (s: Point, d: Point) => link({ source: s, target: d } as never) ?? '';

    linkLayer
      .selectAll<SVGPathElement, d3.HierarchyPointLink<TreeNode>>('path.link')
      .data(root.links(), (l) => String(nodeId(l.target.data)))
      .join(
        (enter) =>
          enter
            .append('path')
            .attr('d', (l) => {
              const o = origin(l.source);
              return linkPath(o, o);
            })
            .style('opacity', 0),
        (update) => update,
        (exit) => {
          exit.filter((l) => !hiddenNow(l.target)).transition(gone).style('opacity', 0).remove();
          exit
            .filter((l) => hiddenNow(l.target))
            .transition(t)
            .style('opacity', 0)
            .attr('d', (l) => {
              const a = into(l.target);
              return linkPath(a, a);
            })
            .remove();
        },
      )
      .attr('class', (l) => `link ${active.has(l.target.data) ? `active-${active.get(l.target.data)}` : ''}`)
      .transition(t)
      .style('opacity', 1)
      .attr('d', (l) => linkPath(l.source, l.target));

    nodeLayer
      .selectAll<SVGGElement, PNode>('g.node')
      .data(nodes, (d) => String(nodeId(d.data)))
      .join(
        (enter) =>
          enter
            .append('g')
            .attr('transform', (d) => {
              const o = origin(d);
              return `translate(${o.x},${o.y})`;
            })
            .style('opacity', 0)
            .on('click', (e, d) => {
              e.stopPropagation();
              onSelectRef.current(d.data);
            })
            .on('mouseenter', (e, d) => setHover({ node: d.data, x: e.clientX, y: e.clientY }))
            .on('mousemove', (e, d) => setHover({ node: d.data, x: e.clientX, y: e.clientY }))
            .on('mouseleave', () => setHover(null)),
        (update) => update,
        (exit) => {
          exit.filter((d) => !hiddenNow(d)).transition(gone).style('opacity', 0).remove();
          exit
            .filter(hiddenNow)
            .transition(t)
            .style('opacity', 0)
            .attr('transform', (d) => {
              const a = into(d);
              return `translate(${a.x},${a.y})`;
            })
            .remove();
        },
      )
      .classed('node', true)
      .classed('clickable', (d) => !!d.data.state || 'id' in d.data)
      .classed('collapsed', (d) => folded(d.data))
      .classed('pointed', (d) => nodeId(d.data) === pointed.current)
      .each(function (d) {
        const g = this as Drawn;
        const extra = folded(d.data) ? badgeOf(d.data) : d.data.children?.length ? 'toggle' : '';
        if (g.__drawn !== d.data || g.__names !== names || g.__extra !== extra || g.__walk !== walk) {
          const sel = d3.select(g);
          drawNode(sel, d.data, names, walk);
          drawFold(sel, d.data, extra, onToggleRef, walk);
          g.__drawn = d.data;
          g.__names = names;
          g.__extra = extra;
          g.__walk = walk;
        }
        if (pulsing.has(nodeId(d.data))) drawPulse(d3.select(g), d.data, names, walk);
      })
      .transition(t)
      .style('opacity', 1)
      .attr('transform', (d) => `translate(${d.x},${d.y})`);

    positions.current = next;

    if (lastFit.current !== fitKey) {
      lastFit.current = fitKey;
      fitRef.current(0);
    } else if (follow) {
      const focus = nodes.filter((d) => pulsing.has(nodeId(d.data)));
      const svg = svgRef.current!;
      const zoom = zoomRef.current!;
      if (focus.length && zoom) {
        const cur = d3.zoomTransform(svg);
        const { width, height } = svg.getBoundingClientRect();
        const [left, top] = cur.apply([
          d3.min(focus, (d) => d.x - sizeOf(d.data).w / 2)!,
          d3.min(focus, (d) => d.y - sizeOf(d.data).h / 2)!,
        ]);
        const [right, bottom] = cur.apply([
          d3.max(focus, (d) => d.x + sizeOf(d.data).w / 2)!,
          d3.max(focus, (d) => d.y + sizeOf(d.data).h / 2)!,
        ]);
        const [rootX, rootY] = cur.apply([focus[0].x, focus[0].y]);
        const shift = (lo: number, hi: number, anchor: number, size: number) => {
          const margin = 40;
          if (hi - lo > size - 2 * margin) return size / 2 - anchor;
          if (lo < margin) return margin - lo;
          if (hi > size - margin) return size - margin - hi;
          return 0;
        };
        const dx = shift(left, right, rootX, width);
        const dy = shift(top, bottom, rootY, height);
        if (dx || dy) {
          d3.select(svg)
            .transition()
            .duration(Math.max(animMs, 200))
            .call(zoom.translateBy, dx / cur.k, dy / cur.k);
        }
      }
    }
  }, [tree, names, changed, animMs, follow, fitKey, collapsed, walk]);

  useEffect(() => {
    const inCall = (n: TreeNode): boolean => regionCall !== undefined && isWithin(n, regionCall);
    const hidesCall = (n: TreeNode): boolean => (n.children ?? []).some((c) => inCall(c) || hidesCall(c));
    const within = (n: TreeNode) =>
      inCall(n) || (!!n.children?.length && collapsed.has(nodeId(n)) && hidesCall(n));
    const viewport = d3.select(viewportRef.current);
    viewport
      .selectAll<SVGGElement, PNode>('g.node')
      .classed('selected', (d) => nodeId(d.data) === selectedId)
      .classed('goal-hl', (d) => goalHighlight !== null && sourceId(d.data) === goalHighlight)
      .classed('in-call', (d) => within(d.data));
    viewport
      .selectAll<SVGPathElement, d3.HierarchyPointLink<TreeNode>>('path.link')
      .classed('in-call', (l) => within(l.target.data));
    d3.select(svgRef.current).classed('has-region', regionCall !== undefined);
  }, [tree, selectedId, goalHighlight, regionCall, collapsed]);

  return (
    <div className="tree-view">
      <svg ref={svgRef} className="tree-svg" onClick={() => onSelect(null)}>
        <g ref={viewportRef}>
          <g className="links" />
          <g className="nodes" />
        </g>
      </svg>
      {hover && (hover.node.state || 'id' in hover.node) && (
        <div className="hover-card" style={{ left: hover.x + 14, top: hover.y + 14 }}>
          <NodeTitle node={hover.node} names={names} walk={walk} />
          {hover.node.state && (
            <div className="hover-answer">
              <span className="muted">{queryVars.join(' ')} = </span>
              <TermView term={hover.node.state.answer.value} names={names} width={50} />
            </div>
          )}
        </div>
      )}
    </div>
  );
});
