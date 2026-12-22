import { ComputedField, Source, Table } from '@hasura/shared/types';
import { GraphQLType } from 'graphql';
import { Relationship } from '../../../../../DatabaseRelationships';
import { TableColumn } from '@hasura/metadata/data-source';

export type Operators = Record<
  string,
  { label: string; items: Array<{ name: string; value: string }> }
>;

export type Permissions = Record<string, any>;

export type Columns = Pick<
  TableColumn,
  'dataType' | 'name' | 'graphQLProperties'
>[];

export type Relationships = Array<Relationship>;

export type Tables = Array<{
  table: Table;
  columns: Columns;
  relationships: Relationships;
  dataSource: Pick<Source, 'kind' | 'name'> | undefined;
  computedFields: ComputedField[];
}>;

export type Operator = {
  name: string;
  inputStructure?: string;
  inputType?: string;
  type: string;
  graphqlType?: GraphQLType;
};

export type Comparator = {
  operators: Array<Operator>;
};

export type Comparators = Record<string, Comparator>;

export type PermissionType =
  | 'column'
  | 'computedField'
  | 'exist'
  | 'relationship'
  | 'object'
  | 'value'
  | 'comparator';

export type RowPermissionsState = {
  operators: Operators;
  permissions: Permissions;
  comparators: Comparators;
  setValue: (path: string[], value: any) => void;
  setKey: (props: { path: string[]; key: any; type?: PermissionType }) => void;
  setPermissions: (permissions: Permissions) => void;
  removeEmptyClause: (path: string[], index: number) => void;
  loadRelationships?: (relationships: Relationships) => void;
  isLoading?: boolean;
  /** True when fetching newly added relationship tables after initial hydration. */
  isFetchingRelatedTables?: boolean;
};

export type TypesContext = {
  types: Record<string, { type: PermissionType }>;
  setType: ({
    type,
    path,
    value,
  }: {
    type: PermissionType;
    path: string[];
    value: any;
  }) => void;
};

export type TableContext = {
  table: Table;
  /** the source of the table */
  source?: string;
  /**
   * the table is the target of a remote database relationship, where the
   * server only accepts a column with a few comparators
   */
  isRemote?: boolean;
  setTable: (table: Table) => void;
  comparator?: string | undefined;
  setComparator: (comparator: string | undefined) => void;
  columns: Columns;
  setColumns: (columns: Columns) => void;
  computedFields: ComputedField[];
  setComputedFields: (computedFields: ComputedField[]) => void;
  relationships: Relationships;
  setRelationships: (relationships: Relationships) => void;
};

export type TableToLoad = { source: string; table: Table }[];
