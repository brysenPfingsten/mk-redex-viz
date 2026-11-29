import { nodeDescription, nodeLabel } from '../lib/labels';
import type { TreeNode, VarNames } from '../types';
import { Tokens } from './TermView';

export function NodeTitle({ node, names }: { node: TreeNode; names: VarNames }) {
  const label = nodeLabel(node, names);
  return (
    <span className="node-title">
      <span className="node-kind">{nodeDescription(node)}</span>
      {label && (
        <code className="node-code">
          <Tokens tokens={label} />
        </code>
      )}
    </span>
  );
}
