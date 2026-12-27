export type PostgresDdlObjectType =
  'table' | 'view' | 'materialized view' | 'foreign table';

/**
 * Maps an introspected Postgres-family `table_type` (from
 * `information_schema.tables`, `pg_matviews`, or partition detection) to the
 * DDL object keyword accepted by `ALTER <object> ... RENAME TO ...` and
 * `DROP <object> ...`.
 *
 * `information_schema.tables` reports regular tables as `BASE TABLE`, and our
 * introspector tags child partitions as `PARTITION`; neither is valid syntax
 * in `ALTER` / `DROP` statements (see
 * https://github.com/hasura/graphql-engine/issues/11002).
 */
export const getPostgresDdlObjectType = (
  tableType?: string,
): PostgresDdlObjectType => {
  switch (tableType?.trim().toUpperCase()) {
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
