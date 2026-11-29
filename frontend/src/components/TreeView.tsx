import * as d3 from 'd3';
import { forwardRef, useEffect, useImperativeHandle, useRef, useState } from 'react';
import { drawNode, drawPulse, nodeSize } from '../lib/drawNode';
import { activePath, isWithin, nodeId, originOf, sourceId } from '../lib/tree';
import type { TreeNode, VarNames } from '../types';
import { NodeTitle } from './NodeTitle';
import { TermView } from './TermView';

const LEVEL = 86;
const SIBLING_GAP = 22;
const COUSIN_GAP = 46;

type PNode = d3.HierarchyPointNode<TreeNode>;
type Point = { x: number; y: number };
type Drawn = SVGGElement & { __drawn?: TreeNode; __names?: VarNames };

export interface TreeViewHandle {
  fit(): void;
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
  onSelect: (node: TreeNode | null) => void;
  animMs: number;
  follow: boolean;
  /** Changing this fits the next tree to the view. */
  fitKey: number;
}

/** The search tree, drawn with d3 and animated between steps. */
export const TreeView = forwardRef<TreeViewHandle, Props>(function TreeView(
  { tree, changed, names, queryVars, selectedId, goalHighlight, regionCall, onSelect, animMs, follow, fitKey },
  ref,
) {
  const svgRef = useRef<SVGSVGElement>(null);
  const viewportRef = useRef<SVGGElement>(null);
  const zoomRef = useRef<d3.ZoomBehavior<SVGSVGElement, unknown> | null>(null);
  const positions = useRef(new Map<number, Point>());
  const bounds = useRef({ x0: 0, x1: 0, y0: 0, y1: 0 });
  const lastFit = useRef(-1);
  const onSelectRef = useRef(onSelect);
  onSelectRef.current = onSelect;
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
  useImperativeHandle(ref, () => ({ fit: () => fitRef.current() }));

  useEffect(() => {
    const svg = d3.select(svgRef.current!);
    const zoom = d3
      .zoom<SVGSVGElement, unknown>()
      .scaleExtent([0.05, 3])
      .on('zoom', (e) => d3.select(viewportRef.current).attr('transform', e.transform.toString()));
    zoomRef.current = zoom;
    svg.call(zoom).on('dblclick.zoom', null);
  }, []);

  useEffect(() => {
    const viewport = d3.select(viewportRef.current!);
    const linkLayer = viewport.select<SVGGElement>('g.links');
    const nodeLayer = viewport.select<SVGGElement>('g.nodes');

    const sizes = new Map<TreeNode, { w: number; h: number }>();
    const sizeOf = (n: TreeNode) => {
      let s = sizes.get(n);
      if (!s) sizes.set(n, (s = nodeSize(n, names)));
      return s;
    };
    const root = d3
      .tree<TreeNode>()
      .nodeSize([1, LEVEL])
      .separation((a, b) => (sizeOf(a.data).w + sizeOf(b.data).w) / 2 + (a.parent === b.parent ? SIBLING_GAP : COUSIN_GAP))(
        d3.hierarchy(tree, (n) => n.children),
      );

    const nodes = root.descendants();
    const old = positions.current;
    const next = new Map<number, Point>();
    for (const d of nodes) next.set(nodeId(d.data), { x: d.x, y: d.y });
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
        (exit) => exit.transition(gone).style('opacity', 0).remove(),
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
        (exit) => exit.transition(gone).style('opacity', 0).remove(),
      )
      .attr('class', (d) => `node ${d.data.state || 'id' in d.data ? 'clickable' : ''}`)
      .each(function (d) {
        const g = this as Drawn;
        if (g.__drawn !== d.data || g.__names !== names) {
          drawNode(d3.select(g), d.data, names);
          g.__drawn = d.data;
          g.__names = names;
        }
        if (changed.has(nodeId(d.data))) drawPulse(d3.select(g), d.data, names);
      })
      .transition(t)
      .style('opacity', 1)
      .attr('transform', (d) => `translate(${d.x},${d.y})`);

    positions.current = next;

    if (lastFit.current !== fitKey) {
      lastFit.current = fitKey;
      fitRef.current(0);
    } else if (follow) {
      const focus = nodes.filter((d) => changed.has(nodeId(d.data)));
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
  }, [tree, names, changed, animMs, follow, fitKey]);

  useEffect(() => {
    const within = (n: TreeNode) => regionCall !== undefined && isWithin(n, regionCall);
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
  }, [tree, selectedId, goalHighlight, regionCall]);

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
          <NodeTitle node={hover.node} names={names} />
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
