import set from 'lodash/set';
import { useCallback, useMemo, useState, createContext } from 'react';
import { Permissions, RowPermissionsState } from './types';
import {
  clonePermissionsState,
  getUnfinishedGroupPaths,
  restoreUnfinishedGroups,
  removeEmptyClause,
  updateKey,
} from './utils/helpers';

export const rowPermissionsContext = createContext<RowPermissionsState>({
  comparators: {},
  operators: {},
  permissions: {},
  setValue: () => {
    /* noop */
  },
  setKey: () => {
    /* noop */
  },
  removeEmptyClause: () => {
    /* noop */
  },
  setPermissions: () => {
    /* noop */
  },
});

export const RowPermissionsProvider = ({
  children,
  operators,
  permissions,
  comparators,
  onPermissionsChange,
  onUnfinishedGroupsChange,
  unfinishedGroupPaths = [],
  loadRelationships,
  isLoading,
  isFetchingRelatedTables,
}: Pick<
  RowPermissionsState,
  | 'permissions'
  | 'operators'
  | 'comparators'
  | 'loadRelationships'
  | 'isLoading'
  | 'isFetchingRelatedTables'
> & {
  children?: React.ReactNode | undefined;
  onPermissionsChange?: (permissions: Permissions) => void;
  onUnfinishedGroupsChange?: (paths: string[][]) => void;
  unfinishedGroupPaths?: string[][];
}) => {
  const [permissionsState, setPermissionsState] = useState<
    Pick<RowPermissionsState, 'permissions' | 'operators'>
  >(() => ({
    operators,
    permissions: restoreUnfinishedGroups(permissions, unfinishedGroupPaths),
  }));
  const stringifiedPermissions = JSON.stringify(permissionsState.permissions);
  const stringifiedServerPermissionsValue = JSON.stringify(permissions);
  const [prevServerPermissions, setPrevServerPermissions] = useState(
    stringifiedServerPermissionsValue,
  );

  const publish = useCallback(
    (state: typeof permissionsState) => {
      setPermissionsState(state);
      onPermissionsChange?.(state.permissions);
      onUnfinishedGroupsChange?.(getUnfinishedGroupPaths(state.permissions));
    },
    [onPermissionsChange, onUnfinishedGroupsChange],
  );

  const setValue = useCallback<RowPermissionsState['setValue']>(
    (path, value) => {
      // Clone deep so we don't run into issues with immutability
      // The issue happens when cloning with spread operator, after submitting and getting an error
      // Using cloneDeep we don't run into this issue
      const clone = clonePermissionsState(permissionsState);
      const newPermissions = set(clone, ['permissions', ...path], value);
      publish(newPermissions);
    },
    [permissionsState, publish],
  );
  const setKey = useCallback<RowPermissionsState['setKey']>(
    ({ key, path, type }) => {
      const newPermissions = updateKey({
        permissionsState,
        newKey: key,
        keyPath: path,
        type,
      });
      publish(newPermissions);
    },
    [permissionsState, publish],
  );

  const setPermissions = useCallback<RowPermissionsState['setPermissions']>(
    (permissions) => {
      publish({ ...permissionsState, permissions });
    },
    [permissionsState, publish],
  );

  const removeClause = useCallback<RowPermissionsState['removeEmptyClause']>(
    (path, index) => publish(removeEmptyClause(permissionsState, path, index)),
    [permissionsState, publish],
  );

  // Set internal state when outside permissions change.
  // This is the React "adjusting state while rendering" pattern: when the
  // server-provided `permissions` prop changes, sync the internal state during
  // render instead of in an effect, which avoids an extra commit/cascading
  // render while preserving identical output.
  if (stringifiedServerPermissionsValue !== prevServerPermissions) {
    setPrevServerPermissions(stringifiedServerPermissionsValue);
    if (stringifiedServerPermissionsValue !== stringifiedPermissions) {
      setPermissionsState((prev) => ({
        ...prev,
        permissions: restoreUnfinishedGroups(permissions, unfinishedGroupPaths),
      }));
    }
  }

  // every entry of the builder reads this context
  const value = useMemo(
    () => ({
      ...permissionsState,
      setValue,
      setKey,
      setPermissions,
      removeEmptyClause: removeClause,
      comparators,
      loadRelationships,
      isLoading,
      isFetchingRelatedTables,
    }),
    [
      permissionsState,
      setValue,
      setKey,
      setPermissions,
      removeClause,
      comparators,
      loadRelationships,
      isLoading,
      isFetchingRelatedTables,
    ],
  );

  return (
    <rowPermissionsContext.Provider value={value}>
      {children}
    </rowPermissionsContext.Provider>
  );
};
