/** A problem with the program, located by character offsets when known. */
export interface Problem {
  message: string;
  /** Start and end as code-point offsets into the text with `\r\n` read as `\n`. */
  start?: number;
  end?: number;
}

/** The 1-based editor line and UTF-16 column of a code-point offset from the server. */
export function offsetToPosition(text: string, offset: number): { line: number; column: number } {
  let line = 1;
  let column = 1;
  let i = 0;
  for (const ch of text.replace(/\r\n/g, '\n')) {
    if (i === offset) break;
    if (ch === '\n') {
      line++;
      column = 1;
    } else {
      column += ch.length;
    }
    i++;
  }
  return { line, column };
}
