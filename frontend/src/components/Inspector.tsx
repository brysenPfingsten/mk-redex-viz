import type { ReactNode } from 'react';
import { useEffect, useMemo, useRef, useState } from 'react';
import { subMap, termText, termVars, varLabel, walkMarked, walkStar } from '../lib/terms';
import type { Reified, State, Term, TreeNode, VarNames } from '../types';
import { NodeTitle } from './NodeTitle';
import { Tok, TermView } from './TermView';

type Tab = 'answer' | 'bindings' | 'constraints' | 'trail' | 'answers';

interface Props {
  node: TreeNode | null;
  state: State | null;
  answers: State[];
  names: VarNames;
  queryVars: string[];
  onSelectGoal: (goalId: string) => void;
  onSelectAnswer: (index: number) => void;
  /** Controls shown beside the selected node's title. */
  actions?: ReactNode;
  /** Show goals and trail entries walked through the selected state. */
  walk?: boolean;
}

const CHAR_PX = 7.8;

function useCharWidth(ref: React.RefObject<HTMLElement | null>, gutter: number) {
  const [chars, setChars] = useState(40);
  useEffect(() => {
    const el = ref.current;
    if (!el) return;
    const ro = new ResizeObserver(([entry]) =>
      setChars(Math.max(16, Math.floor((entry.contentRect.width - gutter) / CHAR_PX))),
    );
    ro.observe(el);
    return () => ro.disconnect();
  }, [ref, gutter]);
  return chars;
}

function AnswerView({ answer, names, queryVars, width }: { answer: Reified; names: VarNames; queryVars: string[]; width: number }) {
  const values =
    queryVars.length > 1 && answer.value.k === 'list' ? answer.value.items : [answer.value];
  return (
    <div className="answer-view">
      <div className="kv-grid">
        {values.map((v, i) => (
          <div className="kv-row" key={i}>
            <span className="kv-key tok tok-var">{queryVars[i] ?? '?'}</span>
            <span className="kv-arrow">=</span>
            <span className="kv-val">
              <TermView term={v} names={names} width={width - 8} />
            </span>
          </div>
        ))}
      </div>
      {answer.diseqs.length > 0 && (
        <div className="diseqs">
          <div className="section-label">where</div>
          {answer.diseqs.map((c, i) => (
            <div className="diseq" key={i}>
              {c.map(([l, r], j) => (
                <span key={j} className="diseq-pair">
                  {j > 0 && <span className="diseq-or">or</span>}
                  <TermView term={l} names={names} width={width / 2} />
                  <span className="op"> ≠ </span>
                  <TermView term={r} names={names} width={width / 2} />
                </span>
              ))}
            </div>
          ))}
        </div>
      )}
    </div>
  );
}

function Bindings({ state, names, queryVars, width }: { state: State; names: VarNames; queryVars: string[]; width: number }) {
  const [resolved, setResolved] = useState(true);
  const [reachableOnly, setReachableOnly] = useState(false);
  const [filter, setFilter] = useState('');

  const sub = useMemo(() => {
    const m = new Map<number, Term>();
    for (const [k, v] of state.sub) if (k.k === 'lvar') m.set(k.v, v);
    return m;
  }, [state]);

  const reachable = useMemo(() => {
    const seen = new Set<number>();
    const stack = queryVars.map((_, i) => i);
    while (stack.length) {
      const v = stack.pop()!;
      if (seen.has(v)) continue;
      seen.add(v);
      const val = sub.get(v);
      if (val) termVars(val).forEach((w) => stack.push(w));
    }
    return seen;
  }, [sub, queryVars]);

  const rows = state.sub
    .filter(([k]) => k.k === 'lvar')
    .map(([k, v]) => ({ v: (k as { v: number }).v, value: resolved ? walkStar(v, sub) : v }))
    .filter((r) => !reachableOnly || reachable.has(r.v))
    .filter((r) => !filter || varLabel(r.v, names).includes(filter) || termText(r.value, names).includes(filter))
    .sort((a, b) => a.v - b.v);

  return (
    <>
      <div className="toolbar-row">
        <div className="segmented" role="group" aria-label="Binding view">
          <button className={resolved ? 'on' : ''} onClick={() => setResolved(true)} title="Follow bindings to the final value (walk*)">
            Resolved
          </button>
          <button className={!resolved ? 'on' : ''} onClick={() => setResolved(false)} title="Bindings exactly as stored">
            Stored
          </button>
        </div>
        <label className="check">
          <input type="checkbox" checked={reachableOnly} onChange={(e) => setReachableOnly(e.target.checked)} />
          From query
        </label>
        <input className="filter" placeholder="Filter" value={filter} onChange={(e) => setFilter(e.target.value)} />
      </div>
      {rows.length === 0 ? (
        <div className="empty-note">{state.sub.length === 0 ? 'The substitution is empty.' : 'No bindings match.'}</div>
      ) : (
        <div className="kv-grid">
          {rows.map((r) => (
            <div className="kv-row" key={r.v}>
              <span className="kv-key">
                <Tok tok={{ text: varLabel(r.v, names), cls: 'var', lvar: r.v }} />
              </span>
              <span className="kv-arrow">↦</span>
              <span className="kv-val">
                <TermView term={r.value} names={names} width={width - 12} />
              </span>
            </div>
          ))}
        </div>
      )}
    </>
  );
}

/** Details of the selected node's state. */
export function Inspector({ node, state, answers, names, queryVars, onSelectGoal, onSelectAnswer, actions, walk = false }: Props) {
  const [tab, setTab] = useState<Tab>('answer');
  const bodyRef = useRef<HTMLDivElement>(null);
  const width = useCharWidth(bodyRef, 24);

  const tabs: [Tab, string, number | null][] = [
    ['answer', 'Answer', null],
    ['bindings', 'Bindings', state?.sub.length ?? null],
    ['constraints', '=/=', state?.dis.length ?? null],
    ['trail', 'Trail', state?.trail.length ?? null],
    ['answers', 'All answers', answers.length],
  ];

  return (
    <aside className="inspector">
      <header className="inspector-head">
        {node ? <NodeTitle node={node} names={names} walk={walk} /> : <span className="muted">Select a node to inspect its state</span>}
        {state && <span className="state-id" title="State id">{state.id}</span>}
      </header>
      {actions && <div className="inspector-actions">{actions}</div>}
      <nav className="tabs" role="tablist">
        {tabs.map(([id, label, count]) => (
          <button key={id} role="tab" aria-selected={tab === id} className={tab === id ? 'on' : ''} onClick={() => setTab(id)}>
            {label}
            {count !== null && count > 0 && <span className="count">{count}</span>}
          </button>
        ))}
      </nav>
      <div className="inspector-body" ref={bodyRef}>
        {tab === 'answers' ? (
          answers.length === 0 ? (
            <div className="empty-note">No answers yet.</div>
          ) : (
            answers.map((a, i) => (
              <button className="answer-card" key={`${a.id}-${i}`} onClick={() => onSelectAnswer(i)}>
                <span className="answer-index">{i + 1}</span>
                <AnswerView answer={a.answer} names={names} queryVars={queryVars} width={width - 4} />
              </button>
            ))
          )
        ) : !state ? (
          <div className="empty-note">This node has no state.</div>
        ) : tab === 'answer' ? (
          <AnswerView answer={state.answer} names={names} queryVars={queryVars} width={width} />
        ) : tab === 'bindings' ? (
          <Bindings state={state} names={names} queryVars={queryVars} width={width} />
        ) : tab === 'constraints' ? (
          state.dis.length === 0 ? (
            <div className="empty-note">No disequality constraints.</div>
          ) : (
            <div className="kv-grid">
              {state.dis.map(([l, r], i) => (
                <div className="kv-row" key={i}>
                  <span className="kv-val wide">
                    <TermView term={l} names={names} width={width / 2} />
                    <span className="op"> ≠ </span>
                    <TermView term={r} names={names} width={width / 2} />
                  </span>
                </div>
              ))}
            </div>
          )
        ) : state.trail.length === 0 ? (
          <div className="empty-note">No unifications yet.</div>
        ) : (
          <ol className="trail">
            {state.trail.map((c, i) => (
              <li key={i}>
                <button onClick={() => onSelectGoal(c.id)} title="Show this goal in the program">
                  <span className="op">(== </span>
                  <TermView term={walk ? walkMarked(c.left, subMap(state)) : c.left} names={names} width={width / 2} />
                  <span> </span>
                  <TermView term={walk ? walkMarked(c.right, subMap(state)) : c.right} names={names} width={width / 2} />
                  <span className="op">)</span>
                </button>
              </li>
            ))}
          </ol>
        )}
      </div>
    </aside>
  );
}
