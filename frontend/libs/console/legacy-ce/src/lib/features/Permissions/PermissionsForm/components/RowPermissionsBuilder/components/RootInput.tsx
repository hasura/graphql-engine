import clsx from 'clsx';
import isEmpty from 'lodash/isEmpty';
import { useContext, useRef } from 'react';
import { PermissionsInput } from './PermissionsInput';
import { rowPermissionsContext } from './RowPermissionsProvider';
import { Token } from './Token';
import { Card } from '@radix-ui/themes';

export const RootInput = () => {
  const ref = useRef<HTMLDivElement>(null);
  const { permissions, isLoading } = useContext(rowPermissionsContext);

  return (
    <Card
      ref={ref}
      className={clsx(
        'p-6 w-full transition-opacity',
        isLoading && 'opacity-60 pointer-events-none select-none',
      )}
      aria-busy={isLoading}
      data-testid={isLoading ? 'RootInputLoading' : 'RootInputReady'}
    >
      <fieldset disabled={isLoading} className="min-w-0">
        <Token token={'{'} />
        <div
          className={clsx(
            `border-dashed border-l border-gray-200`,
            isEmpty(permissions) && 'pl-6',
          )}
          id="permissions-form-builder"
        >
          <PermissionsInput permissions={permissions} path={[]} />
        </div>
        <Token token={'}'} />
      </fieldset>
    </Card>
  );
};
