import { useMemo, useRef, useState } from 'react';
import type { Step } from '../types';

/** Delays between steps while playing, in milliseconds. */
export const DELAYS = [40, 100, 250, 500, 1000, 2000] as const;

interface Props {
  steps: Step[];
  cursor: number;
  visited: number;
  done: boolean;
  fetching: boolean;
  seeking: boolean;
  playing: boolean;
  delay: number;
  onGoTo: (i: number) => void;
  onPrev: () => void;
  onNext: () => void;
  onPrevAnswer: () => void;
  onNextAnswer: () => void;
  onTogglePlay: () => void;
  onDelay: (ms: number) => void;
}

function Icon({ d }: { d: string }) {
  return (
    <svg viewBox="0 0 24 24" width="18" height="18" aria-hidden="true">
      <path d={d} fill="currentColor" />
    </svg>
  );
}

const ICONS = {
  first: 'M6 6h2v12H6zM9.5 12l8.5 6V6z',
  prev: 'M15.5 6v12L7 12z',
  next: 'M8.5 6v12l8.5-6z',
  last: 'M16 6h2v12h-2zM6 18l8.5-6L6 6z',
  play: 'M8 5v14l11-7z',
  pause: 'M6 5h4v14H6zm8 0h4v14h-4z',
  prevAns: 'M11 6v12l-8.5-6zM20 6v12l-8.5-6z',
  nextAns: 'M4 6v12l8.5-6zM13 6v12l8.5-6z',
};

/** Step scrubber with transport controls. */
export function Timeline(p: Props) {
  const max = Math.max(1, p.steps.length - 1);
  const trackRef = useRef<HTMLDivElement>(null);
  const [hoverIdx, setHoverIdx] = useState<number | null>(null);
  const pct = (i: number) => `${(i / max) * 100}%`;
  const current = p.steps[p.cursor];

  const answerTicks = useMemo(
    () => p.steps.flatMap((s, i) => (i > 0 && s.answers > p.steps[i - 1].answers ? [i] : [])),
    [p.steps],
  );

  const idxAt = (clientX: number) => {
    const r = trackRef.current!.getBoundingClientRect();
    return Math.round(Math.max(0, Math.min(1, (clientX - r.left) / r.width)) * max);
  };

  return (
    <footer className="timeline">
      <div className="transport">
        <button onClick={() => p.onGoTo(0)} disabled={p.cursor === 0} title="First step (Home)" aria-label="First step">
          <Icon d={ICONS.first} />
        </button>
        <button onClick={p.onPrevAnswer} disabled={p.cursor === 0} title="Previous answer ([)" aria-label="Previous answer">
          <Icon d={ICONS.prevAns} />
        </button>
        <button onClick={p.onPrev} disabled={p.cursor === 0} title="Step back (←)" aria-label="Step back">
          <Icon d={ICONS.prev} />
        </button>
        <button className="play" onClick={p.onTogglePlay} title="Play / pause (Space)" aria-label={p.playing ? 'Pause' : 'Play'}>
          <Icon d={p.playing ? ICONS.pause : ICONS.play} />
        </button>
        <button onClick={p.onNext} disabled={p.done && p.cursor === p.steps.length - 1} title="Step forward (→)" aria-label="Step forward">
          <Icon d={ICONS.next} />
        </button>
        <button onClick={p.onNextAnswer} disabled={p.done && p.cursor === p.steps.length - 1} title="Next answer (])" aria-label="Next answer">
          <Icon d={ICONS.nextAns} />
        </button>
        <button onClick={() => p.onGoTo(p.steps.length - 1)} disabled={p.cursor === p.steps.length - 1} title="Last computed step (End)" aria-label="Last computed step">
          <Icon d={ICONS.last} />
        </button>
        <select className="speed" value={p.delay} onChange={(e) => p.onDelay(Number(e.target.value))} title="Delay between steps while playing">
          {DELAYS.map((ms) => (
            <option key={ms} value={ms}>
              {ms < 1000 ? `${ms}ms` : `${ms / 1000}s`}
            </option>
          ))}
        </select>
      </div>

      <div className="scrub">
        <div className="scrub-info">
          <span className="step-count">
            Step <strong>{p.cursor}</strong> / {p.steps.length - 1}
            {!p.done && '+'}
          </span>
          <span className="rule" title={current?.rule}>{current?.rule}</span>
          <span className="status">
            {p.seeking ? 'Searching…' : p.fetching ? 'Computing ahead…' : p.done ? 'Finished' : ''}
          </span>
          <span className="answers-count">
            {current?.answers ?? 0} answer{current?.answers === 1 ? '' : 's'}
          </span>
        </div>
        <div
          className="track"
          ref={trackRef}
          onMouseMove={(e) => setHoverIdx(idxAt(e.clientX))}
          onMouseLeave={() => setHoverIdx(null)}
        >
          <div className="track-computed" style={{ width: '100%' }} />
          <div className="track-visited" style={{ width: pct(p.visited) }} />
          {!p.done && <div className={`track-edge ${p.fetching ? 'busy' : ''}`} />}
          {answerTicks.map((i) => (
            <div key={i} className="tick-answer" style={{ left: pct(i) }} title={`Answer at step ${i}`} />
          ))}
          <input
            type="range"
            min={0}
            max={max}
            value={p.cursor}
            onChange={(e) => p.onGoTo(Number(e.target.value))}
            aria-label="Step"
          />
          {hoverIdx !== null && p.steps[hoverIdx] && (
            <div className="track-tip" style={{ left: pct(hoverIdx) }}>
              <strong>{hoverIdx}</strong> {p.steps[hoverIdx].rule}
            </div>
          )}
        </div>
      </div>
    </footer>
  );
}
