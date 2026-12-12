import { Flex } from '@radix-ui/themes';
import { SchemaDropdown } from './SchemaDropdown';
import { Source } from '@hasura/shared/types';

import { PageTitle } from '@hasura/shared/ui';
export function SourceName({ source }: { source: Source }) {
  return (
    <Flex align="center">
      <Flex align="center" gap="2" className="relative">
        <SchemaDropdown source={source} />
        <PageTitle>{source.name}</PageTitle>
      </Flex>
    </Flex>
  );
}
