import { render, screen } from '@testing-library/react';
import userEvent from '@testing-library/user-event';
import { Theme } from '@radix-ui/themes';
import { MemoryRouter } from 'react-router';
import type { Source, Table } from '@hasura/shared/types';
import { TableName } from './TableName';

class ResizeObserverStub {
  observe() {
    /* no-op */
  }
  unobserve() {
    /* no-op */
  }
  disconnect() {
    /* no-op */
  }
}
globalThis.ResizeObserver =
  globalThis.ResizeObserver ?? (ResizeObserverStub as never);

let dropTableSupported = true;
let renameSupported = true;
let mockedTableType: string | undefined = 'BASE TABLE';
const dropTableMock = vi.fn();

vi.mock('@hasura/metadata/api', () => ({
  useUntrackTable: () => ({ mutateAsync: vi.fn(), isPending: false }),
  useErrorNotification: () => vi.fn(),
}));

vi.mock('@hasura/metadata/data-source', () => ({
  useDropTable: () => ({ mutate: dropTableMock, isPending: false }),
  useTrackableTables: () => ({ data: mockedTableType }),
  getDatabaseMethods: () => ({
    modify: {
      ...(dropTableSupported ? { dropTable: () => undefined } : {}),
      ...(renameSupported ? { changeTableName: () => undefined } : {}),
    },
  }),
}));

vi.mock('./RenameTableDialog', () => ({
  RenameTableDialog: ({ currentName }: { currentName: string }) => (
    <div>Rename dialog for {currentName}</div>
  ),
}));

vi.mock('@hasura/metadata/helpers', () => ({
  isNativeDriver: () => false, // avoids rendering CreateRestEndpoint + its deps
}));

const source = { name: 'default', kind: 'postgres' } as Source;
const table = { name: 'orders', schema: 'public' } as unknown as Table;

const setup = () =>
  render(
    <Theme>
      <MemoryRouter>
        <TableName source={source} table={table} tableName="orders" />
      </MemoryRouter>
    </Theme>,
  );

describe('ManageTable TableName actions', () => {
  beforeEach(() => {
    dropTableSupported = true;
    renameSupported = true;
    mockedTableType = 'BASE TABLE';
    dropTableMock.mockReset();
  });

  it('offers Untrack and Delete when the driver supports dropTable', async () => {
    setup();
    await userEvent.click(screen.getByRole('button', { name: /orders/i }));
    expect(screen.getByText('Untrack')).toBeInTheDocument();
    expect(screen.getByText('Delete')).toBeInTheDocument();
  });

  it('hides Delete when the driver does not support dropTable', async () => {
    dropTableSupported = false;
    setup();
    await userEvent.click(screen.getByRole('button', { name: /orders/i }));
    expect(screen.getByText('Untrack')).toBeInTheDocument();
    expect(screen.queryByText('Delete')).not.toBeInTheDocument();
  });

  it('opens the rename dialog from the Rename item', async () => {
    setup();
    await userEvent.click(screen.getByRole('button', { name: /orders/i }));
    await userEvent.click(screen.getByText('Rename'));
    expect(screen.getByText('Rename dialog for orders')).toBeInTheDocument();
  });

  it('hides Rename when the driver does not support changeTableName', async () => {
    renameSupported = false;
    setup();
    await userEvent.click(screen.getByRole('button', { name: /orders/i }));
    expect(screen.getByText('Untrack')).toBeInTheDocument();
    expect(screen.queryByText('Rename')).not.toBeInTheDocument();
  });

  it('passes the introspected tableType to dropTable when deleting a view', async () => {
    mockedTableType = 'VIEW';
    setup();
    await userEvent.click(screen.getByRole('button', { name: /orders/i }));
    await userEvent.click(screen.getByText('Delete'));
    await userEvent.click(screen.getByRole('button', { name: 'Remove' }));
    expect(dropTableMock).toHaveBeenCalledWith(
      { source, table, tableType: 'VIEW', cascade: false },
      expect.any(Object),
    );
  });
});
