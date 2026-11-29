export interface Segment {
  id: string;
  start: number;
  end: number;
}

/** Strip [[id]]…[[/id]] markers, recording the offsets they enclosed. */
export function parseTaggedText(raw: string): { plain: string; segments: Segment[] } {
  const segments: Segment[] = [];
  const stack: { id: string; start: number }[] = [];
  const marker = /\[\[(\/?)([A-Za-z0-9]+)\]\]/g;
  let plain = '';
  let last = 0;
  for (let m; (m = marker.exec(raw)); ) {
    plain += raw.slice(last, m.index);
    last = m.index + m[0].length;
    if (!m[1]) {
      stack.push({ id: m[2], start: plain.length });
    } else {
      const i = stack.map((s) => s.id).lastIndexOf(m[2]);
      if (i >= 0) {
        segments.push({ id: m[2], start: stack[i].start, end: plain.length });
        stack.splice(i, 1);
      }
    }
  }
  return { plain: plain + raw.slice(last), segments };
}
