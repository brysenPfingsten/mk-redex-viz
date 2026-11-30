import { useCallback, useEffect, useMemo, useRef, useState } from 'react';
import { api } from './api';
import { CodeEditor } from './components/CodeEditor';
import { Help } from './components/Help';
import { Inspector } from './components/Inspector';
import { SplitPane } from './components/SplitPane';
import { DELAYS, Timeline } from './components/Timeline';
import { TreeView, type TreeViewHandle } from './components/TreeView';
import { readHash, shareHash } from './lib/share';
import { useProgramCheck } from './hooks/useProgramCheck';
import { callStart, useRun } from './hooks/useRun';
import { autoCollapse, FOCUS_HISTORY, focusOn } from './lib/collapse';
import { examples } from './lib/examples';
import { load, save } from './lib/storage';
import { answerStates, callOf, expandedNode, findNode, nodeId, sourceId, stepOverTarget } from './lib/tree';
import type { Model, TreeNode } from './types';

const FALLBACK_MODELS: Model[] = [
  { id: 'microKanren', label: 'µKanren' },
  { id: 'dfs', label: 'DFS' },
  { id: 'dmitry', label: 'Dmitry et al.' },
];

/** Path from the root to the first node satisfying pred, or null. */
function findPath(tree: TreeNode, pred: (n: TreeNode) => boolean): TreeNode[] | null {
  if (pred(tree)) return [tree];
  for (const c of tree.children ?? []) {
    const hit = findPath(c, pred);
    if (hit) return [tree, ...hit];
  }
  return null;
}

function usePersisted<T>(key: string, initial: T) {
  const [v, setV] = useState<T>(() => load(key, initial));
  useEffect(() => save(key, v), [key, v]);
  return [v, setV] as const;
}

function isTyping(e: KeyboardEvent) {
  const el = e.target as HTMLElement | null;
  return !!el && (el.isContentEditable || ['INPUT', 'TEXTAREA', 'SELECT'].includes(el.tagName) || !!el.closest('.monaco-editor'));
}

/** Collapse choices made by hand during one run. */
interface Folds {
  runId: number;
  collapsed: Set<number>;
  /** Nodes opened by hand, which focus mode leaves open. */
  expanded: Set<number>;
}

export default function App() {
  const [dark, setDark] = usePersisted('dark', false);
  const [code, setCode] = usePersisted('code', examples[0].code);
  const [modelId, setModelId] = usePersisted('model', 'microKanren');
  const [delay, setDelay] = usePersisted<number>('delay', 500);
  const [follow, setFollow] = usePersisted('follow', true);
  const [focusMode, setFocusMode] = usePersisted('focus', false);
  const [walkGoals, setWalkGoals] = usePersisted('walk', false);
  const [folds, setFolds] = useState<Folds>({ runId: -1, collapsed: new Set(), expanded: new Set() });
  const [inspectorOpen, setInspectorOpen] = usePersisted('inspector', true);
  const [models, setModels] = useState<Model[]>(FALLBACK_MODELS);
  const [playing, setPlaying] = useState(false);
  const [selectedId, setSelectedId] = useState<number | null>(null);
  const selectedStateId = useRef<string | null>(null);
  const [goalHighlight, setGoalHighlight] = useState<string | null>(null);
  const [hoveredVar, setHoveredVar] = useState<string | null>(null);
  const treeRef = useRef<TreeViewHandle>(null);

  const run = useRun();
  const s = run.state;
  const running = s.phase === 'running' ? s : null;
  const check = useProgramCheck(code, s.phase === 'editing');
  const step = running?.steps[running.cursor] ?? null;

  useEffect(() => {
    document.documentElement.dataset.theme = dark ? 'dark' : 'light';
  }, [dark]);

  useEffect(() => {
    api.models().then(setModels, () => {});
  }, []);

  useEffect(() => {
    const onOver = (e: MouseEvent) => {
      const el = (e.target as Element | null)?.closest?.('[data-lvar]');
      setHoveredVar(el?.getAttribute('data-lvar') ?? null);
    };
    document.addEventListener('mouseover', onOver);
    return () => document.removeEventListener('mouseover', onOver);
  }, []);

  const selectedPath = useMemo(() => {
    if (!step) return null;
    return (
      (selectedId !== null && findPath(step.tree, (n) => nodeId(n) === selectedId)) ||
      (selectedStateId.current && findPath(step.tree, (n) => n.state?.id === selectedStateId.current)) ||
      null
    );
  }, [step, selectedId]);
  const selectedNode = selectedPath?.[selectedPath.length - 1] ?? null;
  const selectedState = selectedPath?.findLast((n) => n.state)?.state ?? null;

  const select = useCallback((node: TreeNode | null) => {
    setSelectedId(node ? nodeId(node) : null);
    selectedStateId.current = node?.state?.id ?? null;
    setGoalHighlight(node && sourceId(node));
  }, []);

  const startRun = async () => {
    setPlaying(false);
    const init = await run.start(code, modelId);
    if (init) select(init.tree);
  };

  const { start: startProgram, seekStep } = run;
  useEffect(() => {
    let cancelled = false;
    const open = async () => {
      const shared = await readHash(window.location.hash);
      if (!shared || cancelled) return;
      window.history.replaceState(null, '', window.location.pathname + window.location.search);
      const model = FALLBACK_MODELS.some((m) => m.id === shared.model) ? shared.model : FALLBACK_MODELS[0].id;
      setPlaying(false);
      setCode(shared.code);
      setModelId(model);
      const init = await startProgram(shared.code, model);
      if (init) {
        select(init.tree);
        if (shared.step) seekStep(shared.step);
      }
    };
    open();
    window.addEventListener('hashchange', open);
    return () => {
      cancelled = true;
      window.removeEventListener('hashchange', open);
    };
  }, [startProgram, seekStep, select, setCode, setModelId]);

  const saveSvg = () => {
    const text = treeRef.current?.exportSvg();
    if (!text || !running) return;
    const url = URL.createObjectURL(new Blob([text], { type: 'image/svg+xml' }));
    const a = document.createElement('a');
    a.href = url;
    a.download = `minikanren-step-${running.cursor}.svg`;
    a.click();
    setTimeout(() => URL.revokeObjectURL(url), 1000);
  };

  const [shared, setShared] = useState<'idle' | 'copied'>('idle');
  const shareLink = async () => {
    const hash = await shareHash({ code, model: modelId, step: running?.cursor });
    const url = `${window.location.origin}${window.location.pathname}${hash}`;
    try {
      await navigator.clipboard.writeText(url);
      setShared('copied');
      setTimeout(() => setShared('idle'), 1500);
    } catch {
      window.prompt('Copy this link', url);
    }
  };

  const stopRun = () => {
    setPlaying(false);
    select(null);
    run.reset();
  };

  const runFolds = running && folds.runId === running.runId ? folds : null;
  const focusWindow = useMemo(
    () => (running ? running.steps.slice(Math.max(0, running.cursor - FOCUS_HISTORY + 1), running.cursor + 1) : []),
    [running],
  );
  const collapsed = useMemo(() => {
    const out = new Set(runFolds?.collapsed ?? []);
    if (focusMode) {
      const keep = new Set((selectedPath ?? []).map(nodeId));
      autoCollapse(focusWindow, keep, runFolds?.expanded ?? new Set()).forEach((id) => out.add(id));
    }
    return out;
  }, [runFolds, focusMode, focusWindow, selectedPath]);

  const updateFolds = useCallback(
    (f: (c: Set<number>, e: Set<number>) => void) => {
      if (!running) return;
      setFolds((prev) => {
        const same = prev.runId === running.runId;
        const c = new Set(same ? prev.collapsed : []);
        const e = new Set(same ? prev.expanded : []);
        f(c, e);
        return { runId: running.runId, collapsed: c, expanded: e };
      });
    },
    [running],
  );
  const toggleFold = useCallback(
    (node: TreeNode) => {
      const id = nodeId(node);
      const open = collapsed.has(id);
      updateFolds((c, e) => {
        if (open) {
          c.delete(id);
          e.add(id);
        } else {
          c.add(id);
          e.delete(id);
        }
      });
    },
    [collapsed, updateFolds],
  );
  const focusSelection = useCallback(() => {
    if (!step || !selectedNode) return;
    const { collapse, open } = focusOn(step.tree, nodeId(selectedNode));
    updateFolds((c, e) => {
      collapse.forEach((id) => (c.add(id), e.delete(id)));
      open.forEach((id) => (c.delete(id), e.add(id)));
    });
  }, [step, selectedNode, updateFolds]);
  const expandAll = useCallback(() => {
    setFocusMode(false);
    updateFolds((c) => c.clear());
  }, [setFocusMode, updateFolds]);

  const overTarget = running && selectedNode ? stepOverTarget(selectedNode) : null;
  const enclosingCall = selectedNode ? callOf(selectedNode) : undefined;
  const [previewCall, setPreviewCall] = useState<number | undefined>(undefined);
  const regionCall = previewCall !== undefined && previewCall === enclosingCall ? previewCall : undefined;
  const preview = (call: number | null | undefined) =>
    call === null || call === undefined
      ? {}
      : {
          onMouseEnter: () => setPreviewCall(call),
          onMouseLeave: () => setPreviewCall(undefined),
          onFocus: () => setPreviewCall(call),
          onBlur: () => setPreviewCall(undefined),
        };
  const backStart = running && enclosingCall !== undefined ? callStart(running.steps, enclosingCall) : null;

  const stepOver = useCallback(
    (toCompletion: boolean) => {
      if (!overTarget) return;
      setPlaying(false);
      run.stepOver(overTarget, toCompletion);
    },
    [overTarget, run],
  );

  const backToCall = useCallback(() => {
    if (!running || backStart === null || enclosingCall === undefined) return;
    setPlaying(false);
    const index = Math.max(0, backStart - 1);
    run.goTo(index);
    const callNode = findNode(running.steps[index].tree, expandedNode(enclosingCall)!);
    if (callNode) select(callNode);
  }, [running, backStart, enclosingCall, run, select]);

  const atEnd = !!running && running.done && running.cursor === running.steps.length - 1;
  useEffect(() => {
    if (!playing) return;
    if (atEnd) {
      setPlaying(false);
      return;
    }
    const t = setInterval(run.next, delay);
    return () => clearInterval(t);
  }, [playing, delay, atEnd, run.next]);

  useEffect(() => {
    if (!running) return;
    const onKey = (e: KeyboardEvent) => {
      if (isTyping(e) || e.metaKey || e.ctrlKey || e.altKey) return;
      if (e.shiftKey && (e.key === 'ArrowRight' || e.key === 'ArrowLeft')) {
        e.preventDefault();
        if (e.key === 'ArrowRight') stepOver(false);
        else backToCall();
        return;
      }
      const actions: Record<string, () => void> = {
        ArrowRight: run.next,
        ArrowLeft: run.prev,
        ' ': () => setPlaying((p) => !p),
        Home: () => run.goTo(0),
        End: () => run.goTo(running.steps.length - 1),
        ']': run.nextAnswer,
        '[': run.prevAnswer,
        f: () => treeRef.current?.fit(),
        c: () => selectedNode && toggleFold(selectedNode),
        C: focusSelection,
        x: expandAll,
        i: () => setInspectorOpen((o) => !o),
      };
      const action = actions[e.key];
      if (action) {
        e.preventDefault();
        if (e.key !== ' ') setPlaying(false);
        action();
      }
    };
    window.addEventListener('keydown', onKey);
    return () => window.removeEventListener('keydown', onKey);
  }, [running, run, setInspectorOpen, stepOver, backToCall, selectedNode, toggleFold, focusSelection, expandAll]);

  const answers = step ? answerStates(step.tree) : [];
  const animMs = playing ? Math.min(320, 0.8 * delay) : 320;
  const error = s.error;

  const tree = running && step && (
    <TreeView
      ref={treeRef}
      tree={step.tree}
      changed={step.changed}
      names={running.names}
      queryVars={running.queryVars}
      selectedId={selectedNode ? nodeId(selectedNode) : null}
      goalHighlight={goalHighlight}
      regionCall={regionCall}
      collapsed={collapsed}
      onToggle={toggleFold}
      walk={walkGoals}
      onSelect={select}
      animMs={animMs}
      follow={follow}
      fitKey={running.runId}
    />
  );

  return (
    <div className="app">
      {hoveredVar !== null && (
        <style>{`span[data-lvar="${CSS.escape(hoveredVar)}"]{background:var(--var-hl);border-radius:3px}tspan[data-lvar="${CSS.escape(hoveredVar)}"]{fill:var(--accent);font-weight:700}`}</style>
      )}
      <header className="topbar">
        <a href="https://minikanren.org" target="_blank" rel="noreferrer" className="brand">
          <img src={dark ? '/mk_logo_white.png' : '/mk_logo_black.png'} alt="miniKanren" />
        </a>
        <select
          aria-label="Example programs"
          value=""
          disabled={!!running}
          onChange={(e) => {
            const ex = examples.find((x) => x.label === e.target.value);
            if (ex) setCode(ex.code);
          }}
        >
          <option value="" disabled>
            Examples…
          </option>
          {examples.map((ex) => (
            <option key={ex.label} value={ex.label}>
              {ex.label}
            </option>
          ))}
        </select>
        <select aria-label="Semantics" value={modelId} disabled={!!running} onChange={(e) => setModelId(e.target.value)} title="Reduction semantics">
          {models.map((m) => (
            <option key={m.id} value={m.id}>
              {m.label}
            </option>
          ))}
        </select>
        {running ? (
          <button className="primary" onClick={stopRun} title="Stop and edit the program">
            Edit
          </button>
        ) : (
          <button className="primary" onClick={startRun} disabled={s.phase === 'starting'}>
            {s.phase === 'starting' ? 'Starting…' : 'Run'}
          </button>
        )}
        <div className="spacer" />
        {running && (
          <>
            <button onClick={() => treeRef.current?.fit()} title="Fit tree to view (F)">
              Fit
            </button>
            <button onClick={saveSvg} title="Download the tree at this step as an SVG file">
              Save SVG
            </button>
            <label className="check" title="Pan to the part of the tree that changed">
              <input type="checkbox" checked={follow} onChange={(e) => setFollow(e.target.checked)} />
              Follow
            </label>
            <label className="check" title="Collapse branches the search is not working on (C: fold selected, Shift+C: focus selected, X: expand all)">
              <input type="checkbox" checked={focusMode} onChange={(e) => setFocusMode(e.target.checked)} />
              Focus
            </label>
            <label className="check" title="Show goals with their variables replaced by what their state binds them to">
              <input type="checkbox" checked={walkGoals} onChange={(e) => setWalkGoals(e.target.checked)} />
              Walk
            </label>
            <button className={inspectorOpen ? 'on' : ''} onClick={() => setInspectorOpen((o) => !o)} title="Toggle state inspector (I)">
              Inspector
            </button>
          </>
        )}
        <button onClick={shareLink} title="Copy a link to this program, semantics and step">
          {shared === 'copied' ? 'Link copied' : 'Share'}
        </button>
        <Help />
        <button className="icon" onClick={() => setDark((d) => !d)} title="Toggle dark mode" aria-label="Toggle dark mode">
          {dark ? '☀' : '☾'}
        </button>
      </header>

      <SplitPane side="left" initial={420} min={240} max={1000} storageKey="editorWidth" className="main">
        <CodeEditor
          value={code}
          onChange={setCode}
          tagged={running?.html ?? null}
          dark={dark}
          goalHighlight={goalHighlight}
          onTagClick={setGoalHighlight}
          check={running ? null : check}
        />
        <div className="stage">
          {error && (
            <div className="banner" role="alert">
              <pre>{error}</pre>
              <button className="icon" onClick={run.dismissError} aria-label="Dismiss">
                ✕
              </button>
            </div>
          )}
          {running && step ? (
            inspectorOpen ? (
              <SplitPane side="right" initial={380} min={260} max={900} storageKey="inspectorWidth" className="stage-split">
                {tree}
                <Inspector
                  node={selectedNode}
                  state={selectedState}
                  answers={answers}
                  names={running.names}
                  queryVars={running.queryVars}
                  onSelectGoal={setGoalHighlight}
                  walk={walkGoals}
                  onSelectAnswer={(i) => {
                    let n: TreeNode | undefined = step.tree;
                    for (let k = 0; k < i && n; k++) n = n.children?.[0];
                    if (n) select(n);
                  }}
                  actions={
                    (overTarget || backStart !== null) && (
                      <>
                        {overTarget && (
                          <button
                            onClick={() => stepOver(false)}
                            title="Run until this call finishes or pauses at a delay (Shift+→)"
                            {...preview(overTarget.call)}
                          >
                            {overTarget.call === null ? '⤼ Step over call' : '⤼ Finish this call'}
                          </button>
                        )}
                        {overTarget && (
                          <button
                            onClick={() => stepOver(true)}
                            title="Run until this call has nothing left to do, delays included"
                            {...preview(overTarget.call)}
                          >
                            ⇥ Run call to end
                          </button>
                        )}
                        {backStart !== null && (
                          <button
                            onClick={backToCall}
                            title="Go back to just before the enclosing call started (Shift+←)"
                            {...preview(enclosingCall)}
                          >
                            ⤺ Back to call start
                          </button>
                        )}
                      </>
                    )
                  }
                />
              </SplitPane>
            ) : (
              tree
            )
          ) : (
            <div className="placeholder">
              <p>
                Write a program with <code>defrel</code> and a <code>run</code> query, then press <strong>Run</strong> to step through
                its search tree.
              </p>
            </div>
          )}
        </div>
      </SplitPane>

      {running && (
        <Timeline
          steps={running.steps}
          cursor={running.cursor}
          visited={running.visited}
          done={running.done}
          fetching={running.fetching}
          seeking={running.seek !== null}
          playing={playing}
          delay={delay}
          onGoTo={(i) => {
            setPlaying(false);
            run.goTo(i);
          }}
          onPrev={() => {
            setPlaying(false);
            run.prev();
          }}
          onNext={() => {
            setPlaying(false);
            run.next();
          }}
          onPrevAnswer={() => {
            setPlaying(false);
            run.prevAnswer();
          }}
          onNextAnswer={() => {
            setPlaying(false);
            run.nextAnswer();
          }}
          onTogglePlay={() => setPlaying((p) => !p)}
          onDelay={(v) => setDelay(DELAYS.includes(v as (typeof DELAYS)[number]) ? v : 500)}
        />
      )}
    </div>
  );
}
