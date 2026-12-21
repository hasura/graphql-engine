import { runDatabaseMigration } from '@hasura/metadata/api';
import { dropTableCurry, getDropTableOrViewSql } from './dropTable';

vi.mock('@hasura/metadata/api', () => ({
  runDatabaseMigration: vi.fn().mockResolvedValue(undefined),
}));

const mockedRunDatabaseMigration = vi.mocked(runDatabaseMigration);

describe('getDropTableOrViewSql', () => {
  it('builds DROP statements for tables, views, materialized views, and foreign tables', () => {
    const table = { schema: 'public', name: 'orders' };
    expect(getDropTableOrViewSql(table)).toBe('drop table "public"."orders";');
    expect(getDropTableOrViewSql(table, 'view')).toBe(
      'drop view "public"."orders";',
    );
    expect(getDropTableOrViewSql(table, 'materialized view', true)).toBe(
      'drop materialized view "public"."orders" CASCADE;',
    );
    expect(getDropTableOrViewSql(table, 'foreign table', false)).toBe(
      'drop foreign table "public"."orders";',
    );
  });
});

describe('dropTableCurry', () => {
  beforeEach(() => {
    mockedRunDatabaseMigration.mockClear();
  });

  it.each([
    [
      undefined,
      'drop_table_public_orders',
      'drop table "public"."orders";',
      false,
    ],
    [
      'BASE TABLE',
      'drop_table_public_orders',
      'drop table "public"."orders";',
      false,
    ],
    [
      'PARTITION',
      'drop_table_public_orders',
      'drop table "public"."orders";',
      false,
    ],
    [
      'VIEW',
      'drop_view_public_orders',
      'drop view "public"."orders" CASCADE;',
      true,
    ],
    [
      'MATERIALIZED VIEW',
      'drop_materialized_view_public_orders',
      'drop materialized view "public"."orders";',
      false,
    ],
    [
      'FOREIGN TABLE',
      'drop_foreign_table_public_orders',
      'drop foreign table "public"."orders" CASCADE;',
      true,
    ],
  ])(
    'drops %s with migration %s and SQL %s',
    async (tableType, expectedName, expectedSql, cascade) => {
      const dropTable = dropTableCurry('postgres');
      await dropTable({
        dataSourceName: 'default',
        endpoints: {} as never,
        fetchJson: vi.fn() as never,
        isMigration: true,
        table: { schema: 'public', name: 'orders' },
        tableType,
        cascade,
      });

      expect(mockedRunDatabaseMigration).toHaveBeenLastCalledWith(
        expect.objectContaining({
          args: {
            source: { name: 'default', kind: 'postgres' },
            name: expectedName,
            up: [{ sql: expectedSql, cascade }],
            down: [],
          },
        }),
      );
    },
  );
});
