import { PostgresTable } from '../types';
import { PostgresFamilyDriver } from '@hasura/shared/types';
import { DropTableProps } from '../../types';
import { runDatabaseMigration } from '@hasura/metadata/api';
import {
  getPostgresDdlObjectType,
  PostgresDdlObjectType,
} from './ddlObjectType';

export const getDropTableOrViewSql = (
  table: PostgresTable,
  property: PostgresDdlObjectType = 'table',
  cascade?: boolean,
) =>
  `drop ${property} "${table.schema}"."${table.name}"${cascade ? ' CASCADE' : ''};`;

export const dropTableCurry = (kind: PostgresFamilyDriver) => {
  return async ({
    dataSourceName,
    endpoints,
    fetchJson,
    isMigration,
    table,
    tableType,
    cascade,
  }: DropTableProps) => {
    const source = { name: dataSourceName, kind };
    const pgTable = table as PostgresTable;
    const objectType = getPostgresDdlObjectType(tableType);
    const migrationObjectSlug = objectType.replace(/\s+/g, '_');

    return runDatabaseMigration({
      endpoints,
      fetchJson,
      isMigration,
      args: {
        source,
        name: `drop_${migrationObjectSlug}_${pgTable.schema}_${pgTable.name}`,
        up: [
          {
            sql: getDropTableOrViewSql(pgTable, objectType, cascade),
            // run_sql removes the dropped object from the metadata, together
            // with its dependent metadata objects when cascading
            cascade,
          },
        ],
        down: [],
      },
    }).then(() => true);
  };
};
