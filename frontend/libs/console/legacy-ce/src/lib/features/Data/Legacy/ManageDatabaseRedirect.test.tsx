import { render, screen } from '@testing-library/react';
import { ComponentProps } from 'react';
import { MemoryRouter, Route, Routes, useLocation } from 'react-router';
import { ManageDatabaseRedirect } from './ManageDatabaseRedirect';

const Destination = () => {
  const { pathname, search } = useLocation();
  return <div data-testid="destination">{pathname + search}</div>;
};

const renderRedirect = (
  entry: string,
  props: ComponentProps<typeof ManageDatabaseRedirect> = {},
) =>
  render(
    <MemoryRouter initialEntries={[entry]}>
      <Routes>
        <Route
          path="/data/:source/schema/:schema"
          element={<ManageDatabaseRedirect {...props} />}
        />
        <Route
          path="/data/:source/schema/:schema/permissions"
          element={<ManageDatabaseRedirect subroute="permission-summary" />}
        />
        <Route
          path="/data/v2/manage/database"
          element={<ManageDatabaseRedirect {...props} />}
        />
        <Route path="/data/manage/source/:source/*" element={<Destination />} />
      </Routes>
    </MemoryRouter>,
  );

describe('ManageDatabaseRedirect', () => {
  it('redirects the Neon post-connect URL without appending undefined to the source', async () => {
    renderRedirect('/data/default/schema/public');

    expect(await screen.findByTestId('destination')).toHaveTextContent(
      /^\/data\/manage\/source\/default\?tab=schemas$/,
    );
  });

  it('defaults to the tables tab when no schema is present', async () => {
    renderRedirect('/data/v2/manage/database?database=default');

    expect(await screen.findByTestId('destination')).toHaveTextContent(
      /^\/data\/manage\/source\/default\?tab=tables$/,
    );
  });

  it('selects the schemas tab for a schema in the query string', async () => {
    renderRedirect('/data/v2/manage/database?database=default&schema=public');

    expect(await screen.findByTestId('destination')).toHaveTextContent(
      /^\/data\/manage\/source\/default\?tab=schemas$/,
    );
  });

  it.each([
    'tables',
    'relationships',
    'functions',
    'template_gallery',
  ] as const)(
    'honors the explicit %s tab even when a schema is present',
    async (tab) => {
      renderRedirect('/data/default/schema/public', { tab });

      expect(await screen.findByTestId('destination')).toHaveTextContent(
        `/data/manage/source/default?tab=${tab}`,
      );
    },
  );

  it('redirects legacy permissions links to the permission summary subroute', async () => {
    renderRedirect('/data/default/schema/public/permissions');

    expect(await screen.findByTestId('destination')).toHaveTextContent(
      /^\/data\/manage\/source\/default\/permission-summary$/,
    );
  });

  it('preserves URL encoding for source names', async () => {
    renderRedirect('/data/my%20database%23/schema/public');

    expect(await screen.findByTestId('destination')).toHaveTextContent(
      /^\/data\/manage\/source\/my%20database%23\?tab=schemas$/,
    );
  });

  it('shows the existing error for a missing database rather than redirecting', () => {
    renderRedirect('/data/v2/manage/database');

    expect(
      screen.getByText('Something went wrong while parsing the URL parameters'),
    ).toBeInTheDocument();
    expect(screen.queryByTestId('destination')).not.toBeInTheDocument();
  });
});
