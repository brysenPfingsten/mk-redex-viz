/** A term as encoded by the server (racket-server/src/terms.rkt). */
export type Term =
  | { k: 'sym'; v: string }
  | { k: 'str'; v: string }
  | { k: 'num'; v: string }
  | { k: 'bool'; v: boolean }
  | { k: 'nil' }
  | { k: 'lvar'; v: number }
  | { k: 'pvar'; v: string }
  | { k: 'rvar'; v: number }
  | { k: 'list'; items: Term[]; tail?: Term }
  /** Display only: a value shown in place of logic variable `from`, which it is bound to. */
  | { k: 'walked'; from: number; term: Term };

/** A state's "current answer": the query variables as run* would print them. */
export interface Reified {
  value: Term;
  /** One entry per =/= constraint; each is a list of pairs that must not all hold. */
  diseqs: [Term, Term][][];
}

export interface Crumb {
  id: string;
  left: Term;
  right: Term;
}

export interface State {
  id: string;
  sub: [Term, Term][];
  dis: [Term, Term][];
  trail: Crumb[];
  answer: Reified;
}

interface NodeBase {
  children?: TreeNode[];
  state?: State;
  partial?: boolean;
  hasAnswer?: boolean;
}

export type TreeNode = NodeBase &
  (
    | { type: 'Empty' | 'Succeed' | 'Fail' | 'Answer' | 'Delay' }
    | { type: '<-+' | '+->' | 'Conjunction'; /** The source goal this node came from. */ id: string }
    | { type: 'Unify' | 'Disequality'; id: string; left: Term; right: Term }
    | { type: 'Rel-Call'; id: string; rel: string; args: Term[] }
    | { type: 'Goal-Disj' | 'Goal-Conj'; id: string }
    | { type: 'Fresh'; id: string; vars: string[]; binds?: [number, string][] }
    | { type: 'Proceed'; goal: TreeNode }
  );

export type NodeType = TreeNode['type'];

export interface Model {
  id: string;
  label: string;
}

export interface Patch {
  path: number[];
  node: TreeNode;
}

export type CheckResponse = { ok: true } | { ok: false; error: string; start?: number; end?: number };

export interface InitResponse {
  html: string;
  queryVars: string[];
  tree: TreeNode;
  token: string;
}

export interface StepResponse {
  steps: { rule: string; patches: Patch[] }[];
  token: string;
  done: boolean;
}

/** One entry of the client-side history. */
export interface Step {
  index: number;
  rule: string;
  tree: TreeNode;
  /** Ids (see lib/tree.ts nodeId) of the nodes this step created or rewrote. */
  changed: Set<number>;
  /** Number of answers in the answer stream after this step. */
  answers: number;
  /** Relation calls (see lib/tree.ts callOf) whose bodies this step expanded. */
  expanded: number[];
}

/** Names for logic variables, learned from `fresh` nodes as they appear. */
export type VarNames = ReadonlyMap<number, string>;
