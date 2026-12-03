import { PermissionsInput } from '../PermissionsInput';
import { EmptyEntry } from '../EmptyEntry';
import { ConditionalTableProvider } from './ConditionalTableProvider';
import { isComparator } from '../utils';
import { Token } from '../Token';
import isEmpty from 'lodash/isEmpty';
import isPlainObject from 'lodash/isPlainObject';
import { useContext } from 'react';
import { Button } from '@hasura/shared/ui';
import { rowPermissionsContext } from '../RowPermissionsProvider';
import { isLogicalGroup } from '../utils/helpers';

export function ObjectOrArrayEntry({
  k,
  v,
  path,
}: {
  k: string;
  v: any;
  path: string[];
}) {
  const { removeEmptyClause } = useContext(rowPermissionsContext);
  const isGroup = isLogicalGroup(k) && Array.isArray(v);
  return (
    <ConditionalTableProvider path={path}>
      <div
        className={
          !isComparator(k) ? `border-dashed border-l border-gray-200` : ''
        }
      >
        {isGroup ? (
          v.map((clause, index) =>
            isPlainObject(clause) && isEmpty(clause) ? (
              <div key={index} className="ml-6 flex items-center gap-2">
                <Token token="{}" />
                <Button
                  type="button"
                  size="1"
                  mode="default"
                  onClick={() => removeEmptyClause(path, index)}
                >
                  Remove empty condition
                </Button>
              </div>
            ) : (
              <PermissionsInput
                key={index}
                permissions={clause}
                path={[...path, String(index)]}
              />
            ),
          )
        ) : (
          <PermissionsInput permissions={v} path={path} />
        )}
        {Array.isArray(v) && k !== '_table' ? (
          <div className="p-2 ml-6">
            <Token token={'{'} />
            <EmptyEntry path={[...path, `${v.length}`]} keyOnly={isGroup} />
            <Token token={'}'} />
          </div>
        ) : null}
        {isEmpty(v) && isPlainObject(v) && k !== '_table' ? (
          <EmptyEntry path={path} />
        ) : null}
      </div>
    </ConditionalTableProvider>
  );
}
