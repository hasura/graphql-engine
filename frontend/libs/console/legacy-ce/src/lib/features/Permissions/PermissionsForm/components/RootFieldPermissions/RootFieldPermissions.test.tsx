import { render, screen, waitFor } from '@testing-library/react';
import userEvent from '@testing-library/user-event';
import { SimpleForm, Button, AppTheme } from '@hasura/shared/ui';
import { SelectPermissionDefinition } from '@hasura/shared/types';
import { createDefaultValues } from '../../hooks/dataFetchingHooks/useFormData/createDefaultValues';
import { createInsertArgs } from '../../api/utils';
import { schema } from '../../../schema';
import RootFieldPermissions from './RootFieldPermissions';

vi.mock('@hasura/metadata/data-source', async (importOriginal) => ({
  ...(await importOriginal<typeof import('@hasura/metadata/data-source')>()),
  useTableColumns: () => ({
    data: { columns: [{ name: 'id', isPrimaryKey: true }] },
  }),
  useDriverCapabilities: () => ({ data: { subscriptions: true } }),
}));

beforeAll(() => {
  vi.stubGlobal(
    'ResizeObserver',
    class {
      observe() {
        /* jsdom has no layout */
      }
      unobserve() {
        /* jsdom has no layout */
      }
      disconnect() {
        /* jsdom has no layout */
      }
    },
  );
});
afterAll(() => vi.unstubAllGlobals());

const setup = (permission: SelectPermissionDefinition) => {
  const table = { schema: 'public', name: 'author' };
  const defaultValues = createDefaultValues({
    queryType: 'select',
    roleName: 'reader',
    table,
    dataSourceName: 'default',
    tableColumns: [],
    tableComputedFields: [],
    defaultQueryRoot: 'author',
    metadataSource: {
      name: 'default',
      kind: 'postgres',
      configuration: {
        connection_info: { database_url: { from_env: 'DATABASE_URL' } },
      },
      tables: [
        {
          table,
          event_triggers: [],
          select_permissions: [{ role: 'reader', permission }],
        },
      ],
    },
    supportedOperators: [],
    validateInput: { enabled: false },
  });
  const onSubmit = vi.fn();
  render(
    <AppTheme>
      <SimpleForm
        schema={schema}
        options={{ defaultValues }}
        onSubmit={onSubmit}
      >
        <RootFieldPermissions
          source={{ name: 'default', kind: 'postgres' }}
          table={table}
          filterType="no_checks"
        />
        <Button type="submit">Save</Button>
      </SimpleForm>
    </AppTheme>,
  );
  const save = async () => {
    await userEvent.click(screen.getByRole('button', { name: 'Save' }));
    await waitFor(() => expect(onSubmit).toHaveBeenCalled());
    return createInsertArgs({
      dataSourceName: 'default',
      table,
      queryType: 'select',
      role: 'reader',
      accessType: 'fullAccess',
      formData: onSubmit.mock.calls[0][0],
      existingPermissions: [],
      driver: 'postgres',
    })[0].args.permission;
  };
  return { save };
};

const basePermission = { columns: ['id'], filter: {} };
const switchName = /Enable GraphQL root field visibility customization/;

describe('root field metadata defaults', () => {
  it('shows omitted root fields as enabled and preserves omission on save', async () => {
    const { save } = setup(basePermission);
    expect(
      screen.getByText('Root field permissions').parentElement,
    ).toHaveTextContent('all enabled');
    expect(screen.getByRole('switch', { name: switchName })).not.toBeChecked();
    const permission = await save();
    expect(permission).not.toHaveProperty('query_root_fields');
    expect(permission).not.toHaveProperty('subscription_root_fields');
  });

  it('shows explicit empty lists as disabled, with customization on, and preserves them on save', async () => {
    const { save } = setup({
      ...basePermission,
      query_root_fields: [],
      subscription_root_fields: [],
    });
    expect(screen.getByRole('switch', { name: switchName })).toBeChecked();
    expect(
      screen.getByText('Root field permissions').parentElement,
    ).toHaveTextContent('all disabled');
    expect(
      screen
        .getAllByRole('checkbox')
        .every((el) => el.getAttribute('aria-checked') === 'false'),
    ).toBe(true);
    expect(await save()).toMatchObject({
      query_root_fields: [],
      subscription_root_fields: [],
    });
  });

  it.each(['query_root_fields', 'subscription_root_fields'] as const)(
    'keeps an omitted %s enabled when the other list is empty',
    async (omittedKey) => {
      const explicitKey =
        omittedKey === 'query_root_fields'
          ? 'subscription_root_fields'
          : 'query_root_fields';
      const { save } = setup({ ...basePermission, [explicitKey]: [] });
      expect(screen.getByRole('switch', { name: switchName })).toBeChecked();
      expect(
        screen.getByText('Root field permissions').parentElement,
      ).toHaveTextContent('partially enabled');
      // select is enabled by default; by-pk and aggregation require prerequisites.
      const selectBoxes = screen.getAllByRole('checkbox', {
        name: /^select$/,
      });
      expect(
        selectBoxes[omittedKey === 'query_root_fields' ? 0 : 1],
      ).toBeChecked();
      const permission = await save();
      expect(permission[explicitKey]).toEqual([]);
      expect(permission).not.toHaveProperty(omittedKey);
    },
  );

  it('treats null metadata roots as unrestricted', async () => {
    const { save } = setup({
      ...basePermission,
      query_root_fields: null,
      subscription_root_fields: null,
    });
    expect(
      screen.getByText('Root field permissions').parentElement,
    ).toHaveTextContent('all enabled');
    expect(screen.getByRole('switch', { name: switchName })).not.toBeChecked();
    const permission = await save();
    expect(permission).not.toHaveProperty('query_root_fields');
    expect(permission).not.toHaveProperty('subscription_root_fields');
  });

  it('initializes all available fields when enabling customization', async () => {
    const { save } = setup(basePermission);
    await userEvent.click(screen.getByRole('switch', { name: switchName }));
    expect(
      screen.getByText('Root field permissions').parentElement,
    ).toHaveTextContent('all enabled');
    expect(await save()).toMatchObject({
      query_root_fields: ['select'],
      subscription_root_fields: ['select', 'select_stream'],
    });
  });

  it('materializes an unrestricted side only when its checkboxes are edited', async () => {
    const { save } = setup({ ...basePermission, subscription_root_fields: [] });
    await userEvent.click(
      screen.getAllByRole('checkbox', { name: /^select$/ })[0],
    );
    expect(
      screen.getByText('Root field permissions').parentElement,
    ).toHaveTextContent('all disabled');
    expect(await save()).toMatchObject({
      query_root_fields: [],
      subscription_root_fields: [],
    });
  });

  it('toggles an unrestricted side to none without changing the other side', async () => {
    const { save } = setup({
      ...basePermission,
      subscription_root_fields: ['select'],
    });
    await userEvent.click(
      screen.getAllByRole('button', { name: 'Toggle All' })[0],
    );
    expect(await save()).toMatchObject({
      query_root_fields: [],
      subscription_root_fields: ['select'],
    });
  });

  it('shows explicitly listed available fields as enabled', async () => {
    const { save } = setup({
      ...basePermission,
      query_root_fields: ['select'],
      subscription_root_fields: ['select', 'select_stream'],
    });
    expect(
      screen.getByText('Root field permissions').parentElement,
    ).toHaveTextContent('all enabled');
    expect(screen.getByRole('switch', { name: switchName })).toBeChecked();
    expect(await save()).toMatchObject({
      query_root_fields: ['select'],
      subscription_root_fields: ['select', 'select_stream'],
    });
  });

  it('shows all enabled after turning customization off', async () => {
    const { save } = setup({
      ...basePermission,
      query_root_fields: ['select'],
      subscription_root_fields: [],
    });
    await userEvent.click(screen.getByRole('switch', { name: switchName }));
    expect(
      screen.getByText('Root field permissions').parentElement,
    ).toHaveTextContent('all enabled');
    const permission = await save();
    expect(permission).not.toHaveProperty('query_root_fields');
    expect(permission).not.toHaveProperty('subscription_root_fields');
  });
});
