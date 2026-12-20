import { render, screen } from '@testing-library/react';
import { MemoryRouter } from 'react-router';
import { PageContent, PageHeader, PageSection } from './Page';

describe('Page layout primitives', () => {
  it('renders the page title as a single h1 with breadcrumbs, actions and description', () => {
    render(
      <MemoryRouter>
        <PageContent>
          <PageHeader
            breadcrumbs={['Data', 'Manage']}
            title="Data Manager"
            description="Manage your databases"
            actions={<button>Connect Database</button>}
          />
        </PageContent>
      </MemoryRouter>,
    );
    const h1 = screen.getByRole('heading', { level: 1 });
    expect(h1).toHaveTextContent('Data Manager');
    expect(screen.getByTestId('breadcrumbs')).toHaveTextContent('Manage');
    expect(screen.getByText('Manage your databases')).toBeInTheDocument();
    expect(
      screen.getByRole('button', { name: 'Connect Database' }),
    ).toBeInTheDocument();
  });

  it('renders section titles as h2', () => {
    render(
      <PageSection title="Reload metadata" description="Refresh metadata">
        <span>body</span>
      </PageSection>,
    );
    expect(screen.getByRole('heading', { level: 2 })).toHaveTextContent(
      'Reload metadata',
    );
    expect(screen.getByText('body')).toBeInTheDocument();
  });
});
