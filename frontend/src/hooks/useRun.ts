import { useCallback, useEffect, useReducer } from 'react';
import { api } from '../api';
import { answerStates, applyPatches, callSettled, expandedNode, findNode, learnNames, nodeId, type CallTarget } from '../lib/tree';
import type { InitResponse, Step, StepResponse, TreeNode, VarNames } from '../types';

const LOOKAHEAD = 40;
const BATCH = 40;
/** Past this many steps, steps are only fetched on demand. */
const PREFETCH_LIMIT = 5000;
/** How far "next answer" searches before giving up. */
const SEEK_LIMIT = 3000;

export type Seek =
  | { kind: 'next' }
  | { kind: 'answer'; from: number; startLength: number }
  | { kind: 'index'; index: number }
  | ({ kind: 'call'; from: number; startLength: number; scanned: number; toCompletion: boolean } & CallTarget);

export interface Running {
  phase: 'running';
  runId: number;
  model: string;
  html: string;
  queryVars: string[];
  steps: Step[];
  cursor: number;
  /** Furthest step the user has looked at. */
  visited: number;
  token: string;
  done: boolean;
  names: VarNames;
  fetching: boolean;
  seek: Seek | null;
  error: string | null;
}

export type RunState =
  | { phase: 'editing'; runId: number; error: string | null }
  | { phase: 'starting'; runId: number; error: null }
  | Running;

type Action =
  | { type: 'start' }
  | { type: 'started'; init: InitResponse; model: string }
  | { type: 'startFailed'; error: string }
  | { type: 'fetch' }
  | { type: 'fetched'; runId: number; res: StepResponse }
  | { type: 'fetchFailed'; runId: number; error: string }
  | { type: 'goto'; index: number }
  | { type: 'next' }
  | { type: 'prev' }
  | { type: 'nextAnswer' }
  | { type: 'prevAnswer' }
  | { type: 'stepOver'; target: CallTarget; toCompletion: boolean }
  | { type: 'seekStep'; index: number }
  | { type: 'reset' }
  | { type: 'dismissError' };

function countAnswers(tree: TreeNode) {
  return answerStates(tree).length;
}

function moveTo(s: Running, index: number): Running {
  const cursor = Math.max(0, Math.min(index, s.steps.length - 1));
  return { ...s, cursor, visited: Math.max(s.visited, cursor) };
}

function resolveSeek(s: Running): Running {
  const seek = s.seek;
  if (!seek) return s;
  if (seek.kind === 'next') {
    if (s.cursor < s.steps.length - 1) return { ...moveTo(s, s.cursor + 1), seek: null };
    return s.done ? { ...s, seek: null } : s;
  }
  if (seek.kind === 'call') return resolveCall(s, seek);
  if (seek.kind === 'index') {
    if (s.steps.length > seek.index) return { ...moveTo(s, seek.index), seek: null };
    return s.done ? { ...moveTo(s, s.steps.length - 1), seek: null } : s;
  }
  const base = s.steps[seek.from].answers;
  const hit = s.steps.findIndex((st, i) => i > seek.from && st.answers > base);
  if (hit >= 0) return { ...moveTo(s, hit), seek: null };
  if (s.done || s.steps.length - seek.startLength > SEEK_LIMIT) return { ...s, seek: null };
  return s;
}

function resolveCall(s: Running, seek: Extract<Seek, { kind: 'call' }>): Running {
  let target: CallTarget = seek.call === null ? { node: seek.node, call: null } : { node: null, call: seek.call };
  for (let i = seek.scanned + 1; i < s.steps.length; i++) {
    const st = s.steps[i];
    if (target.call === null) {
      const node = target.node;
      const call = st.expanded.find((k) => expandedNode(k) === node);
      if (call !== undefined) target = { node: null, call };
      else if (!findNode(st.tree, node)) return { ...moveTo(s, i), seek: null };
    }
    if (target.call !== null && callSettled(st.tree, target.call, seek.toCompletion)) return { ...moveTo(s, i), seek: null };
  }
  const last = s.steps.length - 1;
  if (s.done || s.steps.length - seek.startLength > SEEK_LIMIT) return { ...moveTo(s, last), seek: null };
  return { ...s, seek: { ...seek, ...target, scanned: last } };
}

/** The step that expanded `call`, if it is in the history. */
export function callStart(steps: Step[], call: number): number | null {
  const i = steps.findIndex((st) => st.expanded.includes(call));
  return i < 0 ? null : i;
}

function reducer(s: RunState, a: Action): RunState {
  switch (a.type) {
    case 'start':
      return { phase: 'starting', runId: s.runId + 1, error: null };
    case 'started': {
      const { init } = a;
      const names = learnNames(init.tree, new Map(), init.queryVars);
      const first: Step = {
        index: 0,
        rule: 'Initial program',
        tree: init.tree,
        changed: new Set([nodeId(init.tree)]),
        answers: countAnswers(init.tree),
        expanded: [],
      };
      return {
        phase: 'running', runId: s.runId, model: a.model, html: init.html, queryVars: init.queryVars,
        steps: [first], cursor: 0, visited: 0, token: init.token, done: false, names,
        fetching: false, seek: null, error: null,
      };
    }
    case 'startFailed':
      return { phase: 'editing', runId: s.runId, error: a.error };
    case 'reset':
      return { phase: 'editing', runId: s.runId + 1, error: null };
    case 'dismissError':
      return { ...s, error: null } as RunState;
  }

  if (s.phase !== 'running') return s;
  switch (a.type) {
    case 'fetch':
      return { ...s, fetching: true };
    case 'fetched': {
      if (a.runId !== s.runId) return s;
      const steps = s.steps.slice();
      let names = s.names;
      let prev = steps[steps.length - 1];
      for (const raw of a.res.steps) {
        const { tree, changed, expanded } = applyPatches(prev.tree, raw.patches);
        for (const p of raw.patches) names = learnNames(p.node, names, s.queryVars);
        prev = { index: steps.length, rule: raw.rule, tree, changed, answers: countAnswers(tree), expanded };
        steps.push(prev);
      }
      return resolveSeek({ ...s, steps, names, token: a.res.token, done: a.res.done, fetching: false });
    }
    case 'fetchFailed':
      if (a.runId !== s.runId) return s;
      return { ...s, fetching: false, seek: null, error: a.error };
    case 'goto':
      return { ...moveTo(s, a.index), seek: null };
    case 'next':
      return resolveSeek({ ...s, seek: { kind: 'next' } });
    case 'prev':
      return { ...moveTo(s, s.cursor - 1), seek: null };
    case 'nextAnswer':
      return resolveSeek({ ...s, seek: { kind: 'answer', from: s.cursor, startLength: s.steps.length } });
    case 'seekStep':
      return resolveSeek({ ...s, seek: { kind: 'index', index: a.index } });
    case 'stepOver':
      return resolveSeek({
        ...s,
        seek: { kind: 'call', from: s.cursor, startLength: s.steps.length, scanned: s.cursor, toCompletion: a.toCompletion, ...a.target },
      });
    case 'prevAnswer': {
      for (let i = s.cursor - 1; i > 0; i--) {
        if (s.steps[i].answers > s.steps[i - 1].answers) return { ...moveTo(s, i), seek: null };
      }
      return { ...moveTo(s, 0), seek: null };
    }
  }
  return s;
}

/** The state of the program being stepped, with prefetching of upcoming steps. */
export function useRun() {
  const [state, dispatch] = useReducer(reducer, { phase: 'editing', runId: 0, error: null });

  const start = useCallback(async (text: string, model: string) => {
    dispatch({ type: 'start' });
    try {
      const init = await api.init(text);
      dispatch({ type: 'started', init, model });
      return init;
    } catch (e) {
      dispatch({ type: 'startFailed', error: (e as Error).message });
      return null;
    }
  }, []);

  const needsFetch =
    state.phase === 'running' &&
    !state.done &&
    !state.fetching &&
    !state.error &&
    (state.seek !== null ||
      (state.steps.length - 1 - state.cursor < LOOKAHEAD && state.steps.length < PREFETCH_LIMIT));

  useEffect(() => {
    if (!needsFetch || state.phase !== 'running') return;
    const { runId, token, model } = state;
    dispatch({ type: 'fetch' });
    api.step(token, model, BATCH).then(
      (res) => dispatch({ type: 'fetched', runId, res }),
      (e: Error) => dispatch({ type: 'fetchFailed', runId, error: e.message }),
    );
  }, [needsFetch, state]);

  return {
    state,
    start,
    reset: useCallback(() => dispatch({ type: 'reset' }), []),
    goTo: useCallback((index: number) => dispatch({ type: 'goto', index }), []),
    next: useCallback(() => dispatch({ type: 'next' }), []),
    prev: useCallback(() => dispatch({ type: 'prev' }), []),
    nextAnswer: useCallback(() => dispatch({ type: 'nextAnswer' }), []),
    prevAnswer: useCallback(() => dispatch({ type: 'prevAnswer' }), []),
    seekStep: useCallback((index: number) => dispatch({ type: 'seekStep', index }), []),
    stepOver: useCallback(
      (target: CallTarget, toCompletion: boolean) => dispatch({ type: 'stepOver', target, toCompletion }),
      [],
    ),
    dismissError: useCallback(() => dispatch({ type: 'dismissError' }), []),
  };
}
