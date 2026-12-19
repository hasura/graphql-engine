import { PostgresTable } from '../types';
import { PostgresFamilyDriver } from '@hasura/shared/types';
import { ChangeTableNameProps } from '../../types';
import { runDatabaseMigration } from '@hasura/metadata/api';

/**
 * Maps an introspected Postgres-family `table_type` (from
 * `information_schema.tables`, `pg_matviews`, or partition detection) to the
 * DDL object keyword accepted by `ALTER <object> ... RENAME TO ...`.
 *
 * `information_schema.tables` reports regular tables as `BASE TABLE`, and our
 * introspector tags child partitions as `PARTITION`; neither is valid syntax
 * in `ALTER ... RENAME TO` (e.g. `alter base table ...` fails with SQLSTATE
 * 42601 — see https://github.com/hasura/graphql-engine/issues/11002).
 */
export const getRenameSqlObjectType = (
  tableType: string,
): 'table' | 'view' | 'materialized view' | 'foreign table' => {
  switch (tableType.trim().toUpperCase()) {
    case 'VIEW':
      return 'view';
    case 'MATERIALIZED VIEW':
      return 'materialized view';
    case 'FOREIGN TABLE':
      return 'foreign table';
    case 'TABLE':
    case 'BASE TABLE':
    case 'PARTITION':
    case 'PARTITIONED TABLE':
    default:
      return 'table';
  }
};

export const renameTableOrView = (
  tableType: string,
  schemaName: string,
  oldName: string,
  newName: string,
) => {
  const objectType = getRenameSqlObjectType(tableType);
  return `\nalter ${objectType} "${schemaName}"."${oldName}" rename to "${newName}";`;
};

export const changeTableNameCurry = (kind: PostgresFamilyDriver) => {
  return async ({
    dataSourceName,
    endpoints,
    fetchJson,
    isMigration,
    table,
    newName,
  }: ChangeTableNameProps) => {
    const source = { name: dataSourceName, kind };
    const pgTable = table.table as PostgresTable;
    const objectType = getRenameSqlObjectType(table.type);
    const migrationObjectSlug = objectType.replace(/\s+/g, '_');

    return runDatabaseMigration({
      endpoints,
      fetchJson,
      isMigration,
      args: {
        source,
        name: `rename_${migrationObjectSlug}_${pgTable.schema}_${pgTable.name}`,
        up: [
          {
            sql: renameTableOrView(
              table.type,
              pgTable.schema,
              pgTable.name,
              newName,
            ),
          },
        ],
        down: [
          {
            sql: renameTableOrView(
              table.type,
              pgTable.schema,
              newName,
              pgTable.name,
            ),
          },
        ],
      },
    }).then(() => true);
  };
};
