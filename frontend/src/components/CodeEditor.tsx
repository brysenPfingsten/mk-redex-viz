import Editor, { type OnMount } from '@monaco-editor/react';
import type * as Monaco from 'monaco-editor';
import { useEffect, useMemo, useRef } from 'react';
import { conf, language } from '../lib/minikanren-language';
import { parseTaggedText, type Segment } from '../lib/tagged';

interface Props {
  value: string;
  onChange: (v: string) => void;
  /** The server's tagged program while a run is in progress. */
  tagged: string | null;
  dark: boolean;
  goalHighlight: string | null;
  onTagClick: (id: string | null) => void;
}

export function CodeEditor({ value, onChange, tagged, dark, goalHighlight, onTagClick }: Props) {
  const editorRef = useRef<Monaco.editor.IStandaloneCodeEditor | null>(null);
  const monacoRef = useRef<typeof Monaco | null>(null);
  const decorations = useRef<Monaco.editor.IEditorDecorationsCollection | null>(null);
  const parsed = useMemo(() => (tagged ? parseTaggedText(tagged) : null), [tagged]);
  const segmentsRef = useRef<Segment[]>([]);
  segmentsRef.current = parsed?.segments ?? [];
  const onTagClickRef = useRef(onTagClick);
  onTagClickRef.current = onTagClick;

  const onMount: OnMount = (editor, monaco) => {
    editorRef.current = editor;
    monacoRef.current = monaco;
    decorations.current = editor.createDecorationsCollection();
    editor.onMouseUp((e) => {
      const pos = e.target.position;
      const model = editor.getModel();
      if (!pos || !model || segmentsRef.current.length === 0) return;
      const offset = model.getOffsetAt(pos);
      const hits = segmentsRef.current.filter((s) => offset >= s.start && offset < s.end);
      const innermost = hits.sort((a, b) => a.end - a.start - (b.end - b.start))[0];
      onTagClickRef.current(innermost?.id ?? null);
    });
  };

  useEffect(() => {
    const editor = editorRef.current;
    const monaco = monacoRef.current;
    const model = editor?.getModel();
    if (!editor || !monaco || !model || !decorations.current) return;
    const segs = parsed && goalHighlight ? parsed.segments.filter((s) => s.id === goalHighlight) : [];
    decorations.current.set(
      segs.flatMap((s) => {
        const a = model.getPositionAt(s.start);
        const b = model.getPositionAt(s.end);
        const lines = [];
        for (let ln = a.lineNumber; ln <= b.lineNumber; ln++) {
          const from = ln === a.lineNumber ? a.column : model.getLineFirstNonWhitespaceColumn(ln);
          const to = ln === b.lineNumber ? b.column : model.getLineLastNonWhitespaceColumn(ln);
          if (from > 0 && to > from) lines.push({ range: new monaco.Range(ln, from, ln, to), options: { className: 'selected-tag-deco' } });
        }
        return lines;
      }),
    );
    if (segs[0]) editor.revealLineInCenterIfOutsideViewport(model.getPositionAt(segs[0].start).lineNumber);
  }, [parsed, goalHighlight]);

  return (
    <div className="editor">
      <Editor
        height="100%"
        language="minikanren"
        value={parsed ? parsed.plain : value}
        beforeMount={(monaco) => {
          if (!monaco.languages.getLanguages().some((l) => l.id === 'minikanren')) {
            monaco.languages.register({ id: 'minikanren' });
            monaco.languages.setLanguageConfiguration('minikanren', conf);
            monaco.languages.setMonarchTokensProvider('minikanren', language);
          }
        }}
        onMount={onMount}
        onChange={(v) => !parsed && onChange(v ?? '')}
        theme={dark ? 'vs-dark' : 'vs'}
        options={{
          readOnly: !!parsed,
          minimap: { enabled: false },
          matchBrackets: 'always',
          tabSize: 2,
          fontSize: 14,
          scrollBeyondLastLine: false,
          automaticLayout: true,
          renderLineHighlight: parsed ? 'none' : 'line',
        }}
      />
    </div>
  );
}
