import { UpdatePermissionDefinition } from '@hasura/shared/types';
import { MetadataTable } from '@hasura/shared/types';

const formatColumns = (columns: string[] | Record<string, boolean>) => {
  if (!Array.isArray(columns)) return columns || {};
  return (
    columns?.reduce((tally, column) => {
      return { ...tally, [column]: true };
    }, {}) || {}
  );
};

const getPermissionsMappedByRole = ({
  tableData,
  key,
  currentRole,
  currentQueryType,
  queryType,
}: {
  tableData: MetadataTable;
  key:
    | 'delete_permissions'
    | 'insert_permissions'
    | 'select_permissions'
    | 'update_permissions';
  currentRole: string;
  currentQueryType: string;
  queryType: string;
}) => {
  const permission = tableData?.[key]?.find(
    (data: { role: string }) => data.role === currentRole,
  )?.permission;
  if (!permission) return null;

  // `tableData` is the metadata object held in the shared react-query cache.
  // Work on a copy: normalising it in place turned e.g. the select
  // permission's `columns` array into a `{ [column]: true }` record, so the
  // next form opened from that cache (Select after Update) no longer
  // recognised any selected column and rendered every checkbox unchecked.
  const perms = { ...permission } as UpdatePermissionDefinition;
  if (currentQueryType === 'pre_update') {
    if (!perms.check) perms.check = perms?.filter;
  }
  if (currentQueryType === 'post_update') {
    if (!perms.filter) perms.filter = perms?.check;
  }
  if (currentQueryType === 'insert') {
    if (!perms.check) perms.check = perms?.filter;
  } else if (currentQueryType === 'select' || currentQueryType === 'delete') {
    if (!perms.filter) perms.filter = perms?.check;
  }

  perms.columns = formatColumns(perms.columns as string[]) as any;

  return {
    queryType,
    data: perms,
  };
};

export const getNonSelectedQueryTypePermissions = (
  tableData: MetadataTable | undefined,
  currentQueryType: string,
  currentRole: string,
) => {
  if (!tableData) return [];
  const metadataKeys = Object.keys(tableData);

  const existingPermissions = metadataKeys
    ?.filter(
      (key) =>
        key === 'update_permissions' ||
        key === 'select_permissions' ||
        key === 'delete_permissions' ||
        key === 'insert_permissions',
    )
    ?.reduce((tally: any[], key: string) => {
      if (key === 'select_permissions' && currentQueryType !== 'select') {
        return [
          ...tally,
          getPermissionsMappedByRole({
            tableData,
            key,
            currentRole,
            currentQueryType,
            queryType: 'select',
          }),
        ].filter(Boolean);
      }
      if (key === 'update_permissions' && currentQueryType !== 'update') {
        const pre = getPermissionsMappedByRole({
          tableData,
          key,
          currentRole,
          currentQueryType: 'pre_update',
          queryType: 'pre_update',
        });
        const post = getPermissionsMappedByRole({
          tableData,
          key,
          currentRole,
          currentQueryType: 'post_update',
          queryType: 'post_update',
        });

        return [...tally, pre, post].filter(Boolean);
      }

      if (key === 'delete_permissions' && currentQueryType !== 'delete') {
        return [
          ...tally,
          getPermissionsMappedByRole({
            tableData,
            key,
            currentRole,
            currentQueryType,
            queryType: 'delete',
          }),
        ].filter(Boolean);
      }

      if (key === 'insert_permissions' && currentQueryType !== 'insert') {
        return [
          ...tally,
          getPermissionsMappedByRole({
            tableData,
            key,
            currentRole,
            currentQueryType,
            queryType: 'insert',
          }),
        ].filter(Boolean);
      }

      return tally;
    }, []);

  return existingPermissions;
};
