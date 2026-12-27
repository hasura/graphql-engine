import { PostgresTable } from '../types';
import { PostgresFamilyDriver } from '@hasura/shared/types';
import { ChangeTableNameProps } from '../../types';
import { runDatabaseMigration } from '@hasura/metadata/api';
import { getPostgresDdlObjectType } from './ddlObjectType';

export { getPostgresDdlObjectType as getRenameSqlObjectType } from './ddlObjectType';

export const renameTableOrView = (
  tableType: string,
  schemaName: string,
  oldName: string,
  newName: string,
) => {
  const objectType = getPostgresDdlObjectType(tableType);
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
    const objectType = getPostgresDdlObjectType(table.type);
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
