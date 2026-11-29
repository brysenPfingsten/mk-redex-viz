import { useState, type ReactNode } from 'react';
import { atomToken, flatWidth, termTokens, varLabel, type Token } from '../lib/terms';
import type { Term, VarNames } from '../types';

const COLLAPSE_AFTER = 8;

export function Tok({ tok }: { tok: Token }) {
  const walked = tok.from !== undefined;
  return (
    <span
      className={`tok tok-${tok.cls}${walked ? ' tok-walked' : ''}`}
      data-lvar={tok.lvar ?? tok.from}
      title={walked ? `${tok.via} ↦` : undefined}
    >
      {tok.text}
    </span>
  );
}

export function Tokens({ tokens }: { tokens: Token[] }) {
  return (
    <>
      {tokens.map((t, i) => (
        <Tok key={i} tok={t} />
      ))}
    </>
  );
}

function ListView({ term, names, width }: { term: Extract<Term, { k: 'list' }>; names: VarNames; width: number }) {
  const [collapsed, setCollapsed] = useState(false);
  const [expanded, setExpanded] = useState(false);
  const toggle = (
    <button className="paren" onClick={() => setCollapsed((c) => !c)} title={collapsed ? 'Expand' : 'Collapse'}>
      (
    </button>
  );

  if (collapsed) {
    return (
      <span className="term-list">
        {toggle}
        <button className="more" onClick={() => setCollapsed(false)}>
          … {term.items.length}
          {term.tail ? '+' : ''}
        </button>
        <span className="tok tok-punct">)</span>
      </span>
    );
  }

  const hidden = !expanded && term.items.length > COLLAPSE_AFTER ? term.items.length - COLLAPSE_AFTER + 1 : 0;
  const shown = hidden ? term.items.slice(0, COLLAPSE_AFTER - 1) : term.items;
  const rows: ReactNode[] = shown.map((item, i) => <TermView key={i} term={item} names={names} width={width - 1} />);
  if (hidden) {
    rows.push(
      <button key="more" className="more" onClick={() => setExpanded(true)}>
        … {hidden} more
      </button>,
    );
  }
  if (term.tail) {
    rows.push(
      <span key="tail">
        <span className="tok tok-punct">. </span>
        <TermView term={term.tail} names={names} width={width - 3} />
      </span>,
    );
  }
  return (
    <span className="term-list">
      {toggle}
      <span className="term-col">
        {rows.map((row, i) => (
          <span className="term-row" key={i}>
            {row}
            {i === rows.length - 1 && <span className="tok tok-punct">)</span>}
          </span>
        ))}
      </span>
    </span>
  );
}

/**
 * A term printed miniKanren-style. It stays on one line when it fits in
 * `width` characters and otherwise lays its elements out one per line.
 */
export function TermView({ term, names, width = 60 }: { term: Term; names: VarNames; width?: number }) {
  if (term.k === 'walked') {
    return (
      <span className="walked" data-lvar={term.from} title={`${varLabel(term.from, names)} ↦`}>
        <TermView term={term.term} names={names} width={width} />
      </span>
    );
  }
  if (term.k !== 'list') return <Tok tok={atomToken(term, names)} />;
  if (flatWidth(term, names) <= width) return <Tokens tokens={termTokens(term, names)} />;
  return <ListView term={term} names={names} width={width} />;
}
