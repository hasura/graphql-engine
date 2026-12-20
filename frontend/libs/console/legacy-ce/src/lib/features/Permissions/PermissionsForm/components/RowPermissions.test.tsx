import { render, screen } from '@testing-library/react';
import userEvent from '@testing-library/user-event';
import { useFormContext } from 'react-hook-form';
import { AppTheme, Button, SimpleForm } from '@hasura/shared/ui';
import { schema } from '../../schema';
import { RowPermissionsSectionWrapper } from './RowPermissions';

const ChangeRowAccess = () => {
  const { setValue } = useFormContext();
  return (
    <Button onClick={() => setValue('filterType', 'no_checks')}>
      Allow all rows
    </Button>
  );
};

describe('row permission summary', () => {
  it.each([
    ['none', 'No access'],
    ['no_checks', 'Without any checks'],
    ['custom', 'With custom checks'],
  ])('summarizes %s from the form check type', (filterType, status) => {
    render(
      <AppTheme>
        <SimpleForm
          schema={schema}
          options={{ defaultValues: { queryType: 'select', filterType } }}
          onSubmit={vi.fn()}
        >
          <RowPermissionsSectionWrapper queryType="select" roleName="reader">
            <div />
          </RowPermissionsSectionWrapper>
        </SimpleForm>
      </AppTheme>,
    );
    expect(
      screen.getByText('Row select permissions').parentElement,
    ).toHaveTextContent(status);
  });

  it('updates the summary when row access changes', async () => {
    render(
      <AppTheme>
        <SimpleForm
          schema={schema}
          options={{
            defaultValues: { queryType: 'select', filterType: 'none' },
          }}
          onSubmit={vi.fn()}
        >
          <RowPermissionsSectionWrapper
            queryType="select"
            roleName="reader"
            defaultOpen
          >
            <ChangeRowAccess />
          </RowPermissionsSectionWrapper>
        </SimpleForm>
      </AppTheme>,
    );
    await userEvent.click(
      screen.getByRole('button', { name: 'Allow all rows' }),
    );
    expect(
      screen.getByText('Row select permissions').parentElement,
    ).toHaveTextContent('Without any checks');
  });
});
