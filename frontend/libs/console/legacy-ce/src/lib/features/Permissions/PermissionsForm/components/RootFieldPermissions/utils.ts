import { TableColumn } from '@hasura/metadata/data-source';
import {
  QueryRootPermissionTypes,
  SubscriptionRootPermissionTypes,
} from './types';
import {
  queryRootPermissionFields,
  subscriptionRootPermissionFields,
} from '@hasura/shared/types';

export type SectionLabelProps = {
  subscriptionRootPermissions: SubscriptionRootPermissionTypes;
  queryRootPermissions: QueryRootPermissionTypes;
  hasEnabledAggregations: boolean;
  hasSelectedPrimaryKeys: boolean;
  isSubscriptionStreamingEnabled: boolean | undefined;
};

export const getSectionStatusLabel = ({
  subscriptionRootPermissions,
  queryRootPermissions,
  hasEnabledAggregations,
  hasSelectedPrimaryKeys,
  isSubscriptionStreamingEnabled,
}: SectionLabelProps) => {
  const prerequisites = {
    hasEnabledAggregations,
    hasSelectedPrimaryKeys,
    isSubscriptionStreamingEnabled,
  };
  const availableQueryFields = queryRootPermissionFields.filter(
    (permission) =>
      !getPermissionCheckboxState({ permission, ...prerequisites }).disabled,
  );
  const availableSubscriptionFields = subscriptionRootPermissionFields.filter(
    (permission) =>
      !getPermissionCheckboxState({ permission, ...prerequisites }).disabled,
  );
  // Each null side independently means all available fields; [] means none.
  const amountOfSelectedPermissions =
    availableQueryFields.filter(
      (field) =>
        queryRootPermissions === null || queryRootPermissions.includes(field),
    ).length +
    availableSubscriptionFields.filter(
      (field) =>
        subscriptionRootPermissions === null ||
        subscriptionRootPermissions.includes(field),
    ).length;
  const amountOfAvailablePermissions =
    availableQueryFields.length + availableSubscriptionFields.length;

  if (amountOfSelectedPermissions === 0) return '  - all disabled';
  if (amountOfSelectedPermissions === amountOfAvailablePermissions) {
    return '  - all enabled';
  }

  return '  - partially enabled';
};

export type PermissionCheckboxStateArg = {
  permission: string;
  hasEnabledAggregations: boolean;
  hasSelectedPrimaryKeys: boolean;
  isSubscriptionStreamingEnabled: boolean | undefined;
};

type SelectByPkCheckboxStateArgs = {
  hasSelectedPrimaryKeys: boolean;
};

export const getSelectByPkCheckboxState = ({
  hasSelectedPrimaryKeys,
}: SelectByPkCheckboxStateArgs) => {
  return {
    disabled: !hasSelectedPrimaryKeys,
    title: !hasSelectedPrimaryKeys
      ? 'Allow access to the table primary key column(s) first'
      : '',
  };
};

type SelectStreamCheckboxStateArg = {
  isSubscriptionStreamingEnabled: boolean | undefined;
};

export const getSelectStreamCheckboxState = ({
  isSubscriptionStreamingEnabled,
}: SelectStreamCheckboxStateArg) => ({
  disabled: !isSubscriptionStreamingEnabled,
  title: !isSubscriptionStreamingEnabled
    ? 'Enable the streaming subscriptions experimental feature first'
    : '',
});

type SelectAggregateCheckboxStateArg = {
  hasEnabledAggregations: boolean;
};

export const getSelectAggregateCheckboxState = ({
  hasEnabledAggregations,
}: SelectAggregateCheckboxStateArg) => {
  return {
    disabled: !hasEnabledAggregations,
    title: !hasEnabledAggregations
      ? 'Enable aggregation queries permissions first'
      : '',
  };
};

export const getPermissionCheckboxState = ({
  permission,
  hasEnabledAggregations,
  hasSelectedPrimaryKeys,
  isSubscriptionStreamingEnabled,
}: PermissionCheckboxStateArg) => {
  switch (permission) {
    case 'select_by_pk':
      return getSelectByPkCheckboxState({
        hasSelectedPrimaryKeys,
      });

    case 'select_stream':
      return getSelectStreamCheckboxState({
        isSubscriptionStreamingEnabled,
      });

    case 'select_aggregate':
      return getSelectAggregateCheckboxState({
        hasEnabledAggregations,
      });
    default:
      return {
        disabled: false,
      };
  }
};

export const hasSelectedPrimaryKey = (
  selectedColumns: Record<string, boolean | undefined>,
  columns: TableColumn[] | undefined,
) => {
  if (!columns?.length) {
    return false;
  }

  return columns.some((column) => {
    const isPrimaryKey = column.isPrimaryKey;
    const colName = column.name;
    const hasPickedColumn = selectedColumns[colName];
    return hasPickedColumn && isPrimaryKey;
  });
};
