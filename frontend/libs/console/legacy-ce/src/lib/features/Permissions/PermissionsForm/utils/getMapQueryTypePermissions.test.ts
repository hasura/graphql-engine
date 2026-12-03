import { MetadataTable } from '@hasura/shared/types';
import { getNonSelectedQueryTypePermissions } from './getMapQueryTypePermissions';
import {
  partiallyAppliedPermissionsData,
  fullyAppliedPermissionsData,
  noAppliedPermissionsData,
  alreadyExistingInsertPermissions,
} from './getMapQueryTypePermissions.mocks';

describe('getMapQueryTypePermissions should', () => {
  test('return existing permissions for table', () => {
    const result = getNonSelectedQueryTypePermissions(
      partiallyAppliedPermissionsData,
      'insert',
      'user',
    );
    expect(result).toEqual([
      {
        queryType: 'select',
        data: {
          columns: { Title: true },
          filter: { AlbumId: { _eq: 'X-Hasura-User-Id' } },
          check: { AlbumId: { _eq: 'X-Hasura-User-Id' } },
        },
      },
      {
        queryType: 'delete',
        data: {
          filter: { AlbumId: { _eq: 'X-Hasura-User-I' } },
          check: { AlbumId: { _eq: 'X-Hasura-User-I' } },
          columns: {},
        },
      },
    ]);
  });

  test('returns all existing permission except the current one', () => {
    const result = getNonSelectedQueryTypePermissions(
      fullyAppliedPermissionsData,
      'insert',
      'user',
    );
    expect(result).toEqual([
      {
        queryType: 'select',
        data: {
          columns: { AlbumId: true, Title: true },
          filter: { ArtistId: { _eq: 'X-Hasura-User-Id' } },
          check: { ArtistId: { _eq: 'X-Hasura-User-Id' } },
        },
      },
      {
        queryType: 'pre_update',
        data: {
          columns: { Title: true },
          filter: { Title: { _eq: 'X-Hasura-User-Id' } },
          check: { Title: { _eq: 'X-Hasura-User-Id' } },
        },
      },
      {
        queryType: 'post_update',
        data: {
          columns: { Title: true },
          filter: { Title: { _eq: 'X-Hasura-User-Id' } },
          check: { Title: { _eq: 'X-Hasura-User-Id' } },
        },
      },
      { queryType: 'delete', data: { filter: {}, check: {}, columns: {} } },
    ]);
  });

  test('return empty array when no permissions have been applied for table', () => {
    const result = getNonSelectedQueryTypePermissions(
      noAppliedPermissionsData,
      'insert',
      'user',
    );

    expect(result).toEqual([]);
  });

  test('does not mutate the metadata table it reads from', () => {
    // Regression test for hasura/graphql-engine#10975: the metadata table comes
    // from the shared react-query cache, so normalising it in place made the
    // select form lose its column selections after visiting the update form.
    const tableData = {
      table: ['Album'],
      select_permissions: [
        {
          role: 'user',
          permission: {
            columns: ['AlbumId', 'Title'],
            filter: { ArtistId: { _eq: 'X-Hasura-User-Id' } },
          },
        },
      ],
      update_permissions: [
        {
          role: 'user',
          permission: {
            columns: ['Title'],
            filter: { Title: { _eq: 'X-Hasura-User-Id' } },
            check: null,
          },
        },
      ],
    } as unknown as MetadataTable;
    const snapshot = structuredClone(tableData);

    const result = getNonSelectedQueryTypePermissions(
      tableData,
      'update',
      'user',
    );

    expect(result).toEqual([
      {
        queryType: 'select',
        data: {
          columns: { AlbumId: true, Title: true },
          filter: { ArtistId: { _eq: 'X-Hasura-User-Id' } },
        },
      },
    ]);

    getNonSelectedQueryTypePermissions(tableData, 'select', 'user');

    expect(tableData).toEqual(snapshot);
  });

  test('returns filters values for select permissions cloning', () => {
    const result = getNonSelectedQueryTypePermissions(
      alreadyExistingInsertPermissions,
      'select',
      'user',
    );

    expect(result).toEqual([
      {
        queryType: 'insert',
        data: {
          check: { ArtistId: { _eq: 'X-Hasura-User-Id' } },
          columns: {},
          filter: { ArtistId: { _eq: 'X-Hasura-User-Id' } },
        },
      },
      {
        queryType: 'delete',
        data: { filter: { ArtistId: { _eq: 1 }, columns: [] }, columns: {} },
      },
    ]);
  });
});
