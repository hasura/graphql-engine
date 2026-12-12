import { FaCompressAlt, FaExpandAlt } from 'react-icons/fa';
import { Flex } from '@radix-ui/themes';

/** Styles the expanded editor like the one-line input it replaces. */
export const expandedEditorTw =
  'block w-full rounded border border-(--gray-a7) bg-(--color-surface) hover:border-(--gray-a8) focus-within:outline-2 focus-within:outline-(--focus-8) focus-within:-outline-offset-1';

type ExpandToggleProps = {
  expanded: boolean;
  onToggle: () => void;
};

/** The icon over the input's right edge that swaps it for an editor. */
export const ExpandToggle = ({ expanded, onToggle }: ExpandToggleProps) => {
  const Icon = expanded ? FaCompressAlt : FaExpandAlt;
  return (
    <Flex
      asChild
      align="center"
      justify="center"
      className="absolute right-1 top-0 z-10 h-(--space-6) w-6 cursor-pointer text-(--gray-a8) hover:text-(--gray-a11)"
    >
      <button
        type="button"
        aria-label={expanded ? 'Collapse' : 'Expand'}
        title={expanded ? 'Collapse' : 'Expand'}
        onClick={onToggle}
      >
        <Icon className="w-3 h-3" />
      </button>
    </Flex>
  );
};
