import { Flex } from '@radix-ui/themes';
import { Key } from './Key';
import { ValueInput } from './ValueInput';

export const EmptyEntry = ({
  path,
  keyOnly,
}: {
  path: string[];
  keyOnly?: boolean;
}) => {
  return (
    <div className="ml-6">
      <Flex gap="4" className="p-2">
        <span className="flex gap-4">
          <Key k={''} path={path} v={null} />
        </span>
        {!keyOnly && <ValueInput value={''} path={path} />}
      </Flex>
    </div>
  );
};
