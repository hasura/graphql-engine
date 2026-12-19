import { runDatabaseMigration } from '@hasura/metadata/api';
import {
  changeTableNameCurry,
  getRenameSqlObjectType,
  renameTableOrView,
} from './changeTableName';

vi.mock('@hasura/metadata/api', () => ({
  runDatabaseMigration: vi.fn().mockResolvedValue(undefined),
}));

const mockedRunDatabaseMigration = vi.mocked(runDatabaseMigration);

describe('getRenameSqlObjectType', () => {
  it.each([
    ['BASE TABLE', 'table'],
    ['TABLE', 'table'],
    ['PARTITION', 'table'],
    ['PARTITIONED TABLE', 'table'],
    ['base table', 'table'],
    ['VIEW', 'view'],
    ['MATERIALIZED VIEW', 'materialized view'],
    ['FOREIGN TABLE', 'foreign table'],
  ])('maps %s to %s', (input, expected) => {
    expect(getRenameSqlObjectType(input)).toBe(expected);
  });
});

describe('renameTableOrView', () => {
  it('generates ALTER TABLE for BASE TABLE (regression for #11002)', () => {
    expect(
      renameTableOrView(
        'BASE TABLE',
        'public',
        'agent_thread_attachment',
        'agent_thread_run_attachment',
      ),
    ).toBe(
      '\nalter table "public"."agent_thread_attachment" rename to "agent_thread_run_attachment";',
    );
  });

  it('generates ALTER TABLE for partitions', () => {
    expect(
      renameTableOrView('PARTITION', 'public', 'events_2026', 'events_2026_q1'),
    ).toBe('\nalter table "public"."events_2026" rename to "events_2026_q1";');
  });

  it('generates ALTER VIEW, ALTER MATERIALIZED VIEW, and ALTER FOREIGN TABLE', () => {
    expect(
      renameTableOrView('VIEW', 'public', 'active_users', 'enabled_users'),
    ).toBe('\nalter view "public"."active_users" rename to "enabled_users";');

    expect(
      renameTableOrView(
        'MATERIALIZED VIEW',
        'public',
        'daily_stats',
        'daily_metrics',
      ),
    ).toBe(
      '\nalter materialized view "public"."daily_stats" rename to "daily_metrics";',
    );

    expect(
      renameTableOrView(
        'FOREIGN TABLE',
        'public',
        'remote_orders',
        'ext_orders',
      ),
    ).toBe(
      '\nalter foreign table "public"."remote_orders" rename to "ext_orders";',
    );
  });
});

describe('changeTableNameCurry', () => {
  beforeEach(() => {
    mockedRunDatabaseMigration.mockClear();
  });

  it('sends valid up/down SQL and slugified migration names for BASE TABLE and MATERIALIZED VIEW', async () => {
    const changeTableName = changeTableNameCurry('postgres');
    const common = {
      dataSourceName: 'default',
      endpoints: {} as never,
      fetchJson: vi.fn() as never,
      isMigration: true,
    };

    await changeTableName({
      ...common,
      table: {
        table: { schema: 'public', name: 'orders' },
        type: 'BASE TABLE',
      },
      newName: 'purchases',
    });

    expect(mockedRunDatabaseMigration).toHaveBeenLastCalledWith(
      expect.objectContaining({
        args: {
          source: { name: 'default', kind: 'postgres' },
          name: 'rename_table_public_orders',
          up: [
            { sql: '\nalter table "public"."orders" rename to "purchases";' },
          ],
          down: [
            { sql: '\nalter table "public"."purchases" rename to "orders";' },
          ],
        },
      }),
    );

    await changeTableName({
      ...common,
      table: {
        table: { schema: 'public', name: 'daily_stats' },
        type: 'MATERIALIZED VIEW',
      },
      newName: 'daily_metrics',
    });

    expect(mockedRunDatabaseMigration).toHaveBeenLastCalledWith(
      expect.objectContaining({
        args: {
          source: { name: 'default', kind: 'postgres' },
          name: 'rename_materialized_view_public_daily_stats',
          up: [
            {
              sql: '\nalter materialized view "public"."daily_stats" rename to "daily_metrics";',
            },
          ],
          down: [
            {
              sql: '\nalter materialized view "public"."daily_metrics" rename to "daily_stats";',
            },
          ],
        },
      }),
    );
  });
});
