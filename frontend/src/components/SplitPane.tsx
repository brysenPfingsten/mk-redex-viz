import { useRef, useState, type ReactNode } from 'react';
import { load, save } from '../lib/storage';

interface Props {
  /** Which side has the adjustable size. */
  side: 'left' | 'right';
  initial: number;
  min: number;
  max: number;
  storageKey: string;
  children: [ReactNode, ReactNode];
  className?: string;
}

/** Two panes side by side with a draggable divider; the size is remembered. */
export function SplitPane({ side, initial, min, max, storageKey, children, className = '' }: Props) {
  const ref = useRef<HTMLDivElement>(null);
  const [size, setSize] = useState(() => load(storageKey, initial));
  const [dragging, setDragging] = useState(false);

  const onPointerDown = (e: React.PointerEvent) => {
    e.preventDefault();
    (e.target as Element).setPointerCapture(e.pointerId);
    setDragging(true);
  };
  const onPointerMove = (e: React.PointerEvent) => {
    if (!dragging || !ref.current) return;
    const r = ref.current.getBoundingClientRect();
    const px = side === 'left' ? e.clientX - r.left : r.right - e.clientX;
    setSize(Math.round(Math.max(min, Math.min(max, px, r.width - 120))));
  };
  const onPointerUp = () => {
    setDragging(false);
    save(storageKey, size);
  };

  const fixed = { flex: `0 0 ${size}px`, width: size };
  return (
    <div ref={ref} className={`split ${dragging ? 'dragging' : ''} ${className}`}>
      <div className="split-pane" style={side === 'left' ? fixed : { flex: 1 }}>
        {children[0]}
      </div>
      <div
        className="split-handle"
        role="separator"
        aria-orientation="vertical"
        onPointerDown={onPointerDown}
        onPointerMove={onPointerMove}
        onPointerUp={onPointerUp}
        onDoubleClick={() => {
          setSize(initial);
          save(storageKey, initial);
        }}
      />
      <div className="split-pane" style={side === 'right' ? fixed : { flex: 1 }}>
        {children[1]}
      </div>
    </div>
  );
}
