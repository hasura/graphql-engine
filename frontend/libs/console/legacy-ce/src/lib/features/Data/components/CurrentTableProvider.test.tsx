import { render, screen } from '@testing-library/react';
import { useContext } from 'react';
import { MemoryRouter, Route, Routes } from 'react-router';
import { vi } from 'vitest';
import CurrentTableProvider from './CurrentTableProvider';
import { CurrentTableContext } from '../context/CurrentTableContext';

vi.mock('../context/DataSourceContext', () => ({
  useDataSourceContext: () => ({
    currentSource: {
      name: 'default',
      tables: [
        { table: { schema: 'public', name: 'album' } },
        { table: { schema: 'public', name: 'track' } },
      ],
    },
  }),
}));

const CurrentTableName = () => {
  const { metadataTable } = useContext(CurrentTableContext);
  return (
    <div data-testid="current-table">
      {(metadataTable.table as { name: string }).name}
    </div>
  );
};

const renderAt = (entry: string) =>
  render(
    <MemoryRouter initialEntries={[entry]}>
      <Routes>
        <Route
          path="/data/:source/schema/:schema/tables/:table"
          element={<CurrentTableProvider />}
        >
          <Route path=":operation" element={<CurrentTableName />} />
        </Route>
      </Routes>
    </MemoryRouter>,
  );

describe('CurrentTableProvider', () => {
  it('resolves the table from the legacy `tables/:table` route', () => {
    renderAt('/data/default/schema/public/tables/track/browse');

    expect(screen.getByTestId('current-table')).toHaveTextContent('track');
    expect(screen.queryByText('Table not found')).not.toBeInTheDocument();
  });

  it('shows not found for a table missing from metadata', () => {
    renderAt('/data/default/schema/public/tables/missing/browse');

    expect(screen.getByText('Table not found')).toBeInTheDocument();
  });
});
