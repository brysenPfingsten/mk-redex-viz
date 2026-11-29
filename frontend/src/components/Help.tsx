import * as d3 from 'd3';
import { useEffect, useRef, useState } from 'react';
import { drawNode } from '../lib/drawNode';
import type { TreeNode } from '../types';

const EMPTY_NAMES = new Map<number, string>();
const st = { id: 's', sub: [], dis: [], trail: [], answer: { value: { k: 'nil' as const }, diseqs: [] } };

const LEGEND: [TreeNode, string][] = [
  [{ type: 'Unify', id: 'u', left: { k: 'pvar', v: 'x' }, right: { k: 'sym', v: 'cat' }, state: st }, 'Goal paired with a state (to be reduced)'],
  [{ type: '<-+', id: 'd' }, 'Disjunction; arrow points at the side being searched'],
  [{ type: 'Conjunction', id: 'c' }, 'Search tree conjoined with a pending goal'],
  [{ type: 'Goal-Disj', id: 'd' }, 'conde clauses not yet distributed'],
  [{ type: 'Goal-Conj', id: 'c' }, 'Goals in sequence'],
  [{ type: 'Delay' }, 'Delayed relation call (interleaving)'],
  [{ type: 'Proceed', goal: { type: 'Rel-Call', id: 'r', rel: 'appendo', args: [] }, state: st }, 'Relation call about to be expanded'],
  [{ type: 'Answer', state: st }, 'Answer found'],
  [{ type: 'Empty' }, 'Failed branch'],
];

const SHORTCUTS: [string, string][] = [
  ['← / →', 'Step back / forward'],
  ['Space', 'Play / pause'],
  ['[ / ]', 'Previous / next answer'],
  ['⇧→', 'Step over the selected relation call'],
  ['⇧←', 'Back to the start of the enclosing call'],
  ['Home / End', 'First / last computed step'],
  ['F', 'Fit tree to view'],
  ['C', 'Collapse / expand the selected node'],
  ['⇧C', 'Collapse everything off the path to the selected node'],
  ['X', 'Expand everything (and leave focus mode)'],
  ['I', 'Toggle inspector'],
  ['Drag / wheel', 'Pan / zoom the tree'],
];

function Swatch({ node }: { node: TreeNode }) {
  const ref = useRef<SVGGElement>(null);
  useEffect(() => {
    if (ref.current) drawNode(d3.select(ref.current), node, EMPTY_NAMES);
  }, [node]);
  const w = ['Unify', 'Proceed'].includes(node.type) ? 150 : 64;
  return (
    <svg className="swatch" width={w * 0.6} height={36} viewBox={`${-w / 2} -30 ${w} 60`}>
      <g ref={ref} className="node" />
    </svg>
  );
}

/** Keyboard shortcuts and a legend of node shapes. */
export function Help() {
  const [open, setOpen] = useState(false);
  return (
    <div className="help">
      <button className="icon" onClick={() => setOpen((o) => !o)} aria-expanded={open} title="Shortcuts and legend">
        ?
      </button>
      {open && (
        <div className="popover" onMouseLeave={() => setOpen(false)}>
          <h3>Legend</h3>
          <ul className="legend">
            {LEGEND.map(([node, text], i) => (
              <li key={i}>
                <Swatch node={node} />
                <span>{text}</span>
              </li>
            ))}
            <li>
              <span className="swatch-var tok tok-var">res₈</span>
              <span>Logic variable: source name with its number</span>
            </li>
            <li>
              <span className="swatch-var tok tok-rvar">_.0</span>
              <span>Fresh variable in a reified answer</span>
            </li>
          </ul>
          <h3>Shortcuts</h3>
          <dl className="shortcuts">
            {SHORTCUTS.map(([k, v]) => (
              <div key={k}>
                <dt>
                  <kbd>{k}</kbd>
                </dt>
                <dd>{v}</dd>
              </div>
            ))}
          </dl>
        </div>
      )}
    </div>
  );
}
