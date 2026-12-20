import get from 'lodash/get';
import isEmpty from 'lodash/isEmpty';
import set from 'lodash/set';
import unset from 'lodash/unset';
import isObjectLike from 'lodash/isObjectLike';
import { RowPermissionsState, PermissionType } from '../types';
import { allOperators } from './comparatorsFromSchema';
import cloneDeepWith from 'lodash/cloneDeepWith';

// The marker is editor-only; an empty array from JSON or metadata has no marker.
const unfinishedGroups = new WeakSet<unknown[]>();

const newUnfinishedGroup = (): unknown[] => {
  const group: unknown[] = [];
  unfinishedGroups.add(group);
  return group;
};

export const clonePermissionsState = <T>(state: T): T =>
  cloneDeepWith(state, (value) =>
    Array.isArray(value) && unfinishedGroups.has(value) && !value.length
      ? newUnfinishedGroup()
      : undefined,
  );

export const hasUnfinishedGroups = (value: unknown): boolean => {
  if (Array.isArray(value)) {
    return (
      (unfinishedGroups.has(value) && !value.length) ||
      value.some(hasUnfinishedGroups)
    );
  }
  return (
    value !== null &&
    typeof value === 'object' &&
    Object.values(value).some(hasUnfinishedGroups)
  );
};

// Persist only draft locations when crossing a form boundary, where values are
// cloned. This also lets a remounted editor restore the markers without
// treating intentional empty groups as drafts.
export const getUnfinishedGroupPaths = (
  value: unknown,
  path: string[] = [],
): string[][] => {
  if (Array.isArray(value) && unfinishedGroups.has(value) && !value.length) {
    return [path];
  }
  return value !== null && typeof value === 'object'
    ? Object.entries(value).flatMap(([key, child]) =>
        getUnfinishedGroupPaths(child, [...path, key]),
      )
    : [];
};

export const restoreUnfinishedGroups = (
  permissions: RowPermissionsState['permissions'],
  paths: string[][],
) => {
  if (!paths.length) return permissions;
  const copy = clonePermissionsState(permissions);
  for (const path of paths) {
    const group = get(copy, path);
    if (Array.isArray(group) && !group.length) unfinishedGroups.add(group);
  }
  return copy;
};

export const isLogicalGroup = (key: string) =>
  key === '_and' || key === '_or' || key === '$and' || key === '$or';

const getKeyPath = ({
  keyPath,
  newKey,
  permissionsState,
  type,
}: {
  permissionsState: Pick<RowPermissionsState, 'permissions' | 'operators'>;
  keyPath: string[];
  newKey: string;
  type?: PermissionType;
}) => {
  // Store value before deleting key
  const value = get(permissionsState, ['permissions', ...keyPath]);
  let path = keyPath;

  const isNestedComparator =
    isComparator(newKey) &&
    newKey !== '_exists' && // ignore _exists which is a special comparator
    path.length >= 1;

  const previousKey = keyPath[keyPath.length - 1];
  // an empty key removes the key, leaving its siblings
  if (newKey === '' && keyPath.length && value !== undefined) {
    return ['permissions', ...replacePath(keyPath, permissionsState)];
  }

  if (
    // Replace an empty logical group when switching its operator.
    isEmptyArray(value, previousKey) ||
    !isEmpty(value) ||
    isNestedComparator
  ) {
    path = replacePath(keyPath, permissionsState);
  }

  if (
    (previousKey === '_not' && newKey === '_and') ||
    (newKey === '_or' && value !== undefined)
  ) {
    path = replacePath(keyPath, permissionsState);
  }

  if (newKey === '') return ['permissions', ...path];

  return appendToPath(path, newKey);
};

function replacePath(
  keyPath: string[],
  permissionsState: Pick<RowPermissionsState, 'permissions' | 'operators'>,
) {
  unset(permissionsState, ['permissions', ...keyPath]);
  return keyPath.slice(0, -1);
}

function appendToPath(path: string[], newKey: string) {
  return ['permissions', ...path, newKey];
}

const getInitialValue = (key: string, type?: PermissionType) => {
  switch (key) {
    case '_and':
    case '_or':
      return newUnfinishedGroup();
    case '_not':
    case '_contains':
    case '_contained_in':
    case '_st_d_within':
    case '_st_within':
    case '_st_3d_d_within':
    case '_st_contains':
    case '_st_crosses':
    case '_st_intersects':
    case '_st_touches':
    case '_st_overlaps':
      return {};
    case '_is_null':
      return false;
    case '_exists':
      return {
        _where: {},
        _table: {},
      };
    case '_nin':
    case '_in':
    case '_has_keys_all':
    case '_has_keys_any':
      return [''];
  }

  switch (type) {
    case 'column':
    case 'computedField':
      // Depends on column type
      return { _eq: '' };
    case 'comparator':
      // Depends on comparator type
      return '';
  }
  return {};
};

export const updateKey = ({
  permissionsState,
  newKey,
  keyPath,
  type,
}: {
  permissionsState: Pick<RowPermissionsState, 'permissions' | 'operators'>;
  newKey: string; // New key to be set
  keyPath: string[]; // Path to the key to be deleted
  type?: PermissionType;
}) => {
  // Clone deep so we don't run into issues with immutability
  // The issue happens when cloning with spread operator, after submitting and getting an error
  // Using cloneDeep we don't run into this issue
  const clone = clonePermissionsState(permissionsState);
  const path = getKeyPath({ permissionsState: clone, keyPath, newKey, type });
  const value =
    newKey === '' ? (get(clone, path) ?? {}) : getInitialValue(newKey, type);

  // If the edit erased the last key of a clause, remove only that clause.
  const index = path[path.length - 1];
  const groupPath = path.slice(0, -1);
  const group = get(clone, groupPath);
  if (
    newKey === '' &&
    path.length === keyPath.length &&
    /^\d+$/.test(index) &&
    isLogicalGroup(groupPath[groupPath.length - 1]) &&
    Array.isArray(group) &&
    isEmpty(value)
  ) {
    group.splice(Number(index), 1);
    if (!group.length) return set(clone, groupPath, newUnfinishedGroup());
    return clone;
  }

  return set(clone, path, value);
};

export const removeEmptyClause = (
  state: Pick<RowPermissionsState, 'permissions' | 'operators'>,
  path: string[],
  index: number,
) => {
  const clone = clonePermissionsState(state);
  const groupPath = ['permissions', ...path];
  const group = get(clone, groupPath);
  if (
    isLogicalGroup(path[path.length - 1]) &&
    Array.isArray(group) &&
    isEmpty(group[index]) &&
    index in group
  ) {
    group.splice(index, 1);
    if (!group.length) set(clone, groupPath, newUnfinishedGroup());
  }
  return clone;
};

export const isComparator = (k: string) => {
  return allOperators.find((o) => o.name === k);
};

export const isPrimitive = (value: any) => {
  return !isObjectLike(value);
};

export function isColumnComparator(comparator: string) {
  return (
    comparator === '_ceq' ||
    comparator === '_cne' ||
    comparator === '_cgt' ||
    comparator === '_cgte' ||
    comparator === '_clt' ||
    comparator === '_clte'
  );
}

function isEmptyArray(value: string, previousKey: string) {
  return (
    Array.isArray(value) &&
    isEmpty(value) &&
    (isLogicalGroup(previousKey) || previousKey === '_not')
  );
}
