import { nodeDescription, nodeLabel, walkChanges } from '../lib/labels';
import type { TreeNode, VarNames } from '../types';
import { Tokens } from './TermView';

/** A node's kind and goal; when walking changes the goal, the other reading is shown below it. */
export function NodeTitle({ node, names, walk = false }: { node: TreeNode; names: VarNames; walk?: boolean }) {
  const label = nodeLabel(node, names, walk);
  const other = walkChanges(node, names) ? nodeLabel(node, names, !walk) : null;
  return (
    <span className="node-title">
      <span className="node-kind">{nodeDescription(node)}</span>
      {label && (
        <code className="node-code">
          <Tokens tokens={label} />
        </code>
      )}
      {other && (
        <code className="node-code node-code-alt">
          <span className="muted">{walk ? 'as written ' : 'walks to '}</span>
          <Tokens tokens={other} />
        </code>
      )}
    </span>
  );
}
