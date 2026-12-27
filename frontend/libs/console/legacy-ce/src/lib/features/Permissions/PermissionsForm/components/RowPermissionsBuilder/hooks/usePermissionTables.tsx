import { getAllTableRelationships } from '../../../../../DatabaseRelationships/utils/tableRelationships';
import { useTablesWithColumns } from './useTablesWithColumns';
import { TableToLoad } from '../components';
import { SuggestedRelationshipWithName } from '../../../../../DatabaseRelationships/components/SuggestedRelationships/hooks/useSuggestedRelationships';
import { TableFkRelationships } from '@hasura/metadata/data-source';
import { Metadata, Source, Table } from '@hasura/shared/types';
import { useMemo, useState } from 'react';

/**
 * The relationships are read from the metadata; only the target of an object
 * relationship on the table's own foreign key comes from that foreign key.
 */
const toForeignKeyConstraints = (
  foreignKeys: TableFkRelationships[],
): SuggestedRelationshipWithName[] =>
  foreignKeys.map((foreignKey) => ({
    type: 'object',
    from: {
      table: foreignKey.from.table,
      columns: foreignKey.from.columns.map((column) => column.trim()),
    },
    to: {
      table: foreignKey.to.table,
      columns: foreignKey.to.columns.map((column) => column.trim()),
    },
    constraintName: foreignKey.name ?? '',
  }));

export const usePermissionTables = ({
  source,
  metadata,
  table,
  initialTablesToLoad,
}: {
  source: Source;
  table: Table;
  metadata: Metadata['metadata'];
  initialTablesToLoad?: TableToLoad;
}) => {
  const [tablesToLoad, setTablesToLoad] = useState<TableToLoad>(() =>
    initialTablesToLoad && initialTablesToLoad.length > 0
      ? initialTablesToLoad
      : [{ table, source: source.name }],
  );

  const {
    data: tables,
    isLoading: isLoadingTables,
    isFetching: isFetchingTables,
    isPlaceholderData,
    isError,
    error,
    refetch,
  } = useTablesWithColumns({
    tablesToLoad,
    metadata,
  });

  // the tables are the same array until they change: the builder renders on
  // every keystroke, and each of its tables reloads relationships when they change
  const permissionTables = useMemo(
    () =>
      tables?.map(
        ({
          metadataTable,
          columns,
          foreignKeys,
          tableReturningComputedFields,
          sourceName,
        }) => {
          return {
            table: metadataTable.table,
            dataSource: metadata.sources?.find(
              (source) => source.name === sourceName,
            ),
            relationships: getAllTableRelationships(
              metadataTable,
              sourceName,
              toForeignKeyConstraints(foreignKeys),
            ),
            columns,
            // computed fields returning a table can't be used in a row permission
            computedFields: (metadataTable.computed_fields ?? []).filter(
              ({ name }) => !tableReturningComputedFields.includes(name),
            ),
          };
        },
      ) ?? [],
    [tables, metadata],
  );

  if (isLoadingTables)
    return {
      isLoading: true,
      isFetching: isFetchingTables,
      isPlaceholderData,
      isError,
      error,
      refetch,
      tablesToLoad,
      setTablesToLoad,
      tables: [],
    };

  return {
    isLoading: false,
    isFetching: isFetchingTables,
    isPlaceholderData,
    isError,
    error,
    refetch,
    tablesToLoad,
    setTablesToLoad,
    tables: permissionTables,
  };
};
