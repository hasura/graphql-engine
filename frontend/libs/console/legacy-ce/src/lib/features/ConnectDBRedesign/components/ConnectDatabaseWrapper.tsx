import { useMetadata } from '@hasura/metadata/api';
import React from 'react';
import { Flex } from '@radix-ui/themes';
import { DatabaseConnectIllustration } from './DatabaseConnectIllustration';
import { PageContent, PageHeader, Separator } from '@hasura/shared/ui';
import { dataRoutes } from '@hasura/shared/utils';

export const ConnectDatabaseWrapper: React.FC<{
  children?: React.ReactNode;
}> = ({ children }) => {
  const { data: metadataSources } = useMetadata((m) => m.metadata.sources);
  const hasSources = !!metadataSources?.length;

  return (
    <PageContent>
      <PageHeader
        breadcrumbs={[
          { title: 'Data', url: dataRoutes.manageDatabase },
          'Connect Database',
        ]}
        title={hasSources ? 'Connect Database' : 'Connect Your First Database'}
        description={
          hasSources
            ? 'Connect a database to access your database objects in your GraphQL API.'
            : 'Connect your first database to access your database objects in your GraphQL API.'
        }
      />
      <Separator size="4" className="mb-6" />
      <div className="max-w-3xl w-full">
        <Flex direction="column">
          <DatabaseConnectIllustration className="mb-4 w-full" />
          {children}
        </Flex>
      </div>
    </PageContent>
  );
};
