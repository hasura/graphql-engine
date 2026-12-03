import { createFormData } from './createFormData';
import { createDefaultValues } from './createDefaultValues';
import { useFormDataCreateDefaultValuesMock, createFormDataMock } from './mock';

const formDataMockResult = {
  roles: ['asdf', 'new', 'sdfsf', 'testrole', 'user'],
  supportedQueries: ['select'],
  tableNames: [{ dataset: 'bigquery_sample', name: 'sample_table' }],
  columns: [
    'Series_reference',
    'Period',
    'Data_value',
    'Suppressed',
    'STATUS',
    'UNITS',
    'Magnitude',
    'Subject',
    'Group',
    'Series_title_1',
    'Series_title_2',
    'Series_title_3',
    'Series_title_4',
    'Series_title_5',
  ],
  computed_fields: [],
};

test('returns correctly formatted formData', () => {
  // createFormData expects a `source: Source` prop (see the real call site
  // in ModifyPermission/index.tsx: `createFormData({ source: dataSource,
  // ... })`), but the mock object stores that same value under
  // `metadataSource` (mirroring how `createDefaultValues` is called with
  // `metadataSource: dataSource`). Map it across rather than spreading the
  // mock as-is, which left `source` (and therefore `source.name`) undefined.
  const result = createFormData({
    ...createFormDataMock,
    source: createFormDataMock.metadataSource,
    validateInput: { enabled: false },
  });
  expect(result).toEqual(formDataMockResult);
});

const defaultValuesMockResult: ReturnType<typeof createDefaultValues> = {
  queryType: 'select',
  filterType: 'custom',
  columns: {
    Series_reference: false,
    Period: false,
    Data_value: false,
    Suppressed: false,
    STATUS: false,
    UNITS: false,
    Magnitude: false,
    Subject: false,
    Group: false,
    Series_title_1: false,
    Series_title_2: false,
    Series_title_3: false,
    Series_title_4: false,
    Series_title_5: false,
  },
  supportedOperators: [
    { name: 'equals', value: '_eq' },
    { name: 'not equals', value: '_neq' },
    { name: 'in', value: '_in', defaultValue: '[]' },
    { name: 'nin', value: '_nin', defaultValue: '[]' },
    { name: '>', value: '_gt' },
    { name: '<', value: '_lt' },
    { name: '>=', value: '_gte' },
    { name: '<=', value: '_lte' },
    { name: 'like', value: '_like', defaultValue: '%%' },
    { name: 'not like', value: '_nlike', defaultValue: '%%' },
  ],
  comment: '',
  filter: { _not: { Data_value: { _eq: 1337 } } },
  // The mock's `asdf` select permission for `sample_table` has no `limit`
  // field at all, so getRowCount (createDefaultValues/utils.ts) correctly
  // returns '' (it only returns a non-empty string when `permission.limit`
  // is set).
  rowCount: '',
  aggregationEnabled: false,
  // customRootFieldEnabled and validateInput are real fields on
  // PermissionsSchema (see libs/console/legacy-ce/src/lib/features/Permissions/schema/index.ts)
  // that createDefaultValues always includes: customRootFieldEnabled is
  // derived from whether query_root_fields/subscription_root_fields are
  // set (false here, since the mock's permission sets neither), and
  // validateInput is passed straight through from the caller (undefined
  // here, since the mock doesn't provide one).
  customRootFieldEnabled: false,
  validateInput: undefined,
  operators: {
    filter: {
      name: '_not',
      typeName: '_not',
      type: 'boolOperator',
      _not: {
        name: 'Data_value',
        typeName: 'Data_value',
        type: 'column',
        columnOperator: '_eq',
      },
    },
  },
  query_root_fields: null,
  subscription_root_fields: null,
  computed_fields: [],
};

test('use default values returns values correctly', () => {
  const result = createDefaultValues(useFormDataCreateDefaultValuesMock);

  expect(result).toEqual(defaultValuesMockResult);
});
