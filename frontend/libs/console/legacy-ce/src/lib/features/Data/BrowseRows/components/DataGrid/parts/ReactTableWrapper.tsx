import { TableColumn, TableRow } from '@hasura/metadata/data-source';
import { Source, Table as HasuraTable } from '@hasura/shared/types';
import {
  IconButton,
  IndicatorCard,
  sortableSelectableResizableTableFeatures,
  SortableSelectableResizableTableFeatures,
  Table,
  Text,
} from '@hasura/shared/ui';
import { Checkbox, Flex, Link } from '@radix-ui/themes';
import {
  FaCaretDown,
  FaCaretUp,
  FaChevronDown,
  FaChevronRight,
  FaExternalLinkAlt,
  FaLink,
} from 'react-icons/fa';
import {
  ColumnDef,
  ColumnSort,
  OnChangeFn,
  RowSelectionState,
  createColumnHelper,
  flexRender,
  useTable,
} from '@tanstack/react-table';
import React, { useMemo, useState } from 'react';
import clsx from 'clsx';
import { Relationship } from '../../../../../DatabaseRelationships';
import { RowOptionsButton } from './RowOptionsButton';
import { useNavigate } from 'react-router';
import { dataRoutes, getTableDisplayName } from '@hasura/shared/utils';
import { RowDialog } from './RowDialog';
import { BinaryValue } from './BinaryValue';
import { EditRowDialog } from './EditRowDialog';
import { toCloneRowState } from '../../../../InsertRow/cloneRow';
import {
  formatCellValue,
  getDefaultColumnSize,
  orderColumnsByDefinition,
  useStoredColumnSizing,
} from '../utils';

interface ReactTableWrapperProps {
  disabled: boolean;
  isRowsSelectionEnabled: boolean;
  selectedRows: RowSelectionState;
  onRowsSelect: OnChangeFn<RowSelectionState>;
  onRowDelete: (row: Record<string, any>) => void;
  /** called once a row is edited, e.g. to reload the rows */
  onRowEdited?: () => void;
  relationships?: {
    allRelationships: Relationship[];
    onClick: (props: { relationship: Relationship; rowData: TableRow }) => void;
    onClose: (relationshipName: string) => void;
    activeRelationships?: string[];
  };
  rows: TableRow[];
  sort?: {
    sorting: ColumnSort[];
    setSorting: React.Dispatch<React.SetStateAction<ColumnSort[]>>;
  };
  tableColumns: TableColumn[];
  source: Source;
  table: HasuraTable;
}

const columnHelper = createColumnHelper<
  SortableSelectableResizableTableFeatures,
  TableRow
>();

export const ReactTableWrapper: React.FC<ReactTableWrapperProps> = ({
  isRowsSelectionEnabled,
  onRowsSelect,
  onRowDelete,
  onRowEdited,
  relationships,
  rows,
  sort,
  tableColumns: _tableColumns,
  disabled,
  selectedRows,
  source,
  table,
}) => {
  const [currentActiveRow, setCurrentActiveRow] = useState<Record<
    string,
    any
  > | null>(null);
  const navigate = useNavigate();
  // a row is cloned in the Insert Row tab, prefilled through the router state
  const cloneRow = (row: Record<string, unknown>) =>
    navigate(dataRoutes.manageTable(source.name, table, 'insert'), {
      state: toCloneRowState(row),
    });
  const [rowToEdit, setRowToEdit] = useState<Record<string, any> | null>(null);
  // rows expanded in place to show their full, wrapped values (as in the
  // legacy browse grid); the "Open" dialog is still available for long values
  const [expandedRows, setExpandedRows] = useState<Record<string, boolean>>({});
  const [columnSizing, setColumnSizing] = useStoredColumnSizing(
    source.name,
    table,
  );

  const primaryKeyNames = _tableColumns
    .filter((column) => column.isPrimaryKey)
    .flatMap((column) => [column.name, column.graphQLProperties?.name]);
  const rowKeys = Object.keys(rows?.[0] ?? []);
  // a key column missing from the rows (e.g. CockroachDB's hidden `rowid` of
  // a table without a primary key) can't be used to target a row
  const primaryKeyColumns = _tableColumns
    .filter((column) => column.isPrimaryKey)
    .map((column) => column.name);
  const hasPrimaryKey =
    primaryKeyColumns.length > 0 &&
    primaryKeyColumns.every((name) => rowKeys.includes(name));
  // columns are shown in table definition order, as in the legacy browse
  // grid and in the Modify tab, and stay stable across queries
  const columns = orderColumnsByDefinition(rowKeys, _tableColumns);

  // row keys are the database or the GraphQL names of the columns
  const binaryColumns = _tableColumns
    .filter((column) => column.consoleDataType === 'binary')
    .flatMap((column) => [column.name, column.graphQLProperties?.name]);
  // downloads are named after the row's primary key, or its position
  const getBinaryFileName = (row: Record<string, unknown>, column: string) => {
    const rowId = hasPrimaryKey
      ? primaryKeyColumns.map((name) => String(row[name])).join('_')
      : String(rows.indexOf(row as TableRow) + 1);
    return `${getTableDisplayName(table)}-${column}-${rowId}.bin`;
  };

  const tableColumns = columns.map((column) =>
    columnHelper.accessor((row) => row[column], {
      id: column,
      size: getDefaultColumnSize(
        _tableColumns.find(
          (c) => c.name === column || c.graphQLProperties?.name === column,
        ),
      ),
      header: () => <span key={column}>{column}</span>,
      // binary values have no meaningful order
      enableSorting: !binaryColumns.includes(column),
      enableMultiSort: !binaryColumns.includes(column),
      cell: (info: any) => {
        const cellValue = info.getValue();
        if (binaryColumns.includes(column) && typeof cellValue === 'string') {
          return (
            <BinaryValue
              value={cellValue}
              fileName={getBinaryFileName(info.row.original, column)}
              data-testid={`@download-${column}`}
            />
          );
        }

        const isPrimaryKey = primaryKeyNames.includes(column);
        // primary keys identify the row, so they are never truncated
        const value =
          formatCellValue(cellValue, isPrimaryKey ? Infinity : undefined) ?? '';
        // primary key values open the row dialog, same as the "Open" row option
        return isPrimaryKey ? (
          <Link
            onClick={() => setCurrentActiveRow(info.row.original)}
            className="cursor-pointer!"
            data-testid={`@open-row-${column}`}
          >
            {value}
          </Link>
        ) : (
          <>{value}</>
        );
      },
    }),
  );

  const relationshipColumns = useMemo(
    () =>
      (relationships?.allRelationships ?? []).reduce<
        ColumnDef<
          SortableSelectableResizableTableFeatures,
          TableRow,
          TableRow
        >[]
      >((cols, relationship) => {
        if (relationship.type !== 'localRelationship') return cols;

        return [
          ...cols,
          columnHelper.accessor((row) => row, {
            id: relationship.name,
            header: () => (
              <Flex align="center" gap="1" key={relationship.name}>
                <FaLink />
                {relationship.name}
              </Flex>
            ),
            cell: (info: any) =>
              (relationships?.activeRelationships ?? []).includes(
                relationship.name,
              ) ? (
                <Text
                  color="red"
                  className="cursor-pointer"
                  onClick={() => relationships?.onClose(relationship.name)}
                  data-testid={`@view-relationship-${relationship.name}-goto-link`}
                >
                  <FaExternalLinkAlt />
                </Text>
              ) : (
                <Link
                  onClick={() => {
                    relationships?.onClick({
                      relationship,
                      rowData: info.row.original,
                    });
                  }}
                  className="cursor-pointer!"
                  data-testid={`@view-relationship-${relationship.name}`}
                >
                  View
                </Link>
              ),
          }),
        ];
      }, []),
    [relationships],
  );

  const relationshipNames =
    relationships?.allRelationships.map((rel) => rel.name) ?? [];

  const ReactTable = useTable({
    features: sortableSelectableResizableTableFeatures,
    data: rows,
    columns: columnHelper.columns([
      columnHelper.display({
        id: 'selected',
        size: 88,
        enableResizing: false,
        enableSorting: false,
        enableMultiSort: false,
        header: ({ table }) => (
          <Flex align="center" justify="end" className="w-full pr-1">
            <Checkbox
              checked={
                table.getIsSomeRowsSelected()
                  ? 'indeterminate'
                  : table.getIsAllRowsSelected()
              }
              onClick={table.getToggleAllRowsSelectedHandler()}
              disabled={!isRowsSelectionEnabled || !hasPrimaryKey || disabled}
            />
          </Flex>
        ),
        cell: ({ row }) => (
          <Flex
            align="center"
            justify="between"
            gap="2"
            className="flex-1 pr-1 group-hover:opacity-100"
          >
            <RowOptionsButton
              row={row.original}
              onOpen={(r: any) => setCurrentActiveRow(r)}
              onClone={cloneRow}
              // without a primary key, the row can't be targeted
              onEdit={hasPrimaryKey ? (r: any) => setRowToEdit(r) : undefined}
              onDelete={hasPrimaryKey ? onRowDelete : undefined}
            />
            <Checkbox
              checked={row.getIsSelected()}
              onClick={row.getToggleSelectedHandler()}
              disabled={!isRowsSelectionEnabled || !hasPrimaryKey || disabled}
            />
          </Flex>
        ),
      }),
      ...tableColumns,
      ...relationshipColumns,
    ]),
    onRowSelectionChange: onRowsSelect,
    columnResizeMode: 'onChange',
    onColumnSizingChange: setColumnSizing,
    state: {
      sorting: sort?.sorting,
      rowSelection: selectedRows,
      columnSizing,
    },
    onSortingChange: sort?.setSorting,
  });

  if (!rows.length) return <IndicatorCard>No rows Available</IndicatorCard>;

  return (
    <>
      <Table.Root variant="surface" className="overflow-auto max-h-[65vh]">
        <Table.Header>
          {ReactTable.getHeaderGroups().map((headerGroup, id) => (
            <Table.Row key={`${headerGroup.id}-${id}`}>
              {headerGroup.headers.map((header, i) => (
                <Table.RowHeaderCell
                  key={`cell-${i}`}
                  className="relative"
                  style={{
                    width: header.getSize(),
                    minWidth: header.getSize(),
                  }}
                >
                  {header.isPlaceholder ? null : (
                    <div
                      onClick={header.column.getToggleSortingHandler()}
                      className={clsx(
                        'font-bold',
                        relationshipNames.includes(header.id)
                          ? 'pointer-events-none'
                          : 'pointer-events-auto',
                        header.column.getCanSort()
                          ? 'cursor-pointer select-none flex gap-4 items-center'
                          : '',
                      )}
                      key={`header-item-${header.id}`}
                    >
                      {flexRender(
                        header.column.columnDef.header,
                        header.getContext(),
                      )}
                      {header?.id === 'options-button' ||
                        (!relationshipNames.includes(header.id) &&
                          header.column.getCanSort() &&
                          ({
                            asc: <FaCaretUp />,
                            desc: <FaCaretDown />,
                          }[header.column.getIsSorted() as string] ?? (
                            <span className="flex flex-col">
                              <FaCaretUp />
                              <FaCaretDown style={{ marginTop: '-5px' }} />
                            </span>
                          )))}
                    </div>
                  )}
                  {header.column.getCanResize() && (
                    <div
                      role="separator"
                      aria-orientation="vertical"
                      aria-label={`Resize ${header.id}`}
                      data-testid={`@resize-${header.id}`}
                      onMouseDown={header.getResizeHandler()}
                      onTouchStart={header.getResizeHandler()}
                      onDoubleClick={() => header.column.resetSize()}
                      onClick={(e) => e.stopPropagation()}
                      className="absolute right-0 top-0 h-full w-1.5 cursor-col-resize select-none touch-none hover:bg-(--accent-8)"
                    />
                  )}
                </Table.RowHeaderCell>
              ))}
            </Table.Row>
          ))}
        </Table.Header>

        <Table.Body>
          {ReactTable.getRowModel().rows.map((row) => (
            <Table.Row key={row.id} data-testid={`@table-row-${row.id}`}>
              {row.getVisibleCells().map((cell, i) => {
                const isExpanded = !!expandedRows[row.id];
                if (i === 0)
                  return (
                    <Table.Cell
                      key={`${row.id}-${i}`}
                      style={{
                        width: cell.column.getSize(),
                        minWidth: cell.column.getSize(),
                      }}
                      className="whitespace-nowrap overflow-hidden align-top"
                    >
                      <Flex align="center" gap="1" className="w-full">
                        <IconButton
                          variant="ghost"
                          radius="full"
                          size="1"
                          aria-label={
                            expandedRows[row.id] ? 'Collapse row' : 'Expand row'
                          }
                          aria-expanded={!!expandedRows[row.id]}
                          data-testid={`@expand-row-${row.id}`}
                          onClick={() =>
                            setExpandedRows((current) => ({
                              ...current,
                              [row.id]: !current[row.id],
                            }))
                          }
                        >
                          {expandedRows[row.id] ? (
                            <FaChevronDown />
                          ) : (
                            <FaChevronRight />
                          )}
                        </IconButton>
                        {flexRender(
                          cell.column.columnDef.cell,
                          cell.getContext(),
                        )}
                      </Flex>
                    </Table.Cell>
                  );

                return (
                  <Table.Cell
                    key={`${row.id}-${i}`}
                    data-testid={`@table-cell-${row.id}-${i}`}
                    style={{
                      width: cell.column.getSize(),
                      maxWidth: cell.column.getSize(),
                    }}
                    className={clsx(
                      'overflow-hidden',
                      isExpanded
                        ? 'whitespace-pre-wrap break-words align-top'
                        : 'whitespace-nowrap text-ellipsis',
                    )}
                    title={
                      isExpanded ||
                      !columns.includes(cell.column.id) ||
                      binaryColumns.includes(cell.column.id)
                        ? undefined
                        : (formatCellValue(cell.getValue(), 200) ?? undefined)
                    }
                  >
                    {flexRender(cell.column.columnDef.cell, cell.getContext())}
                  </Table.Cell>
                );
              })}
            </Table.Row>
          ))}
        </Table.Body>
      </Table.Root>
      {currentActiveRow && (
        <RowDialog
          row={currentActiveRow}
          onClose={() => setCurrentActiveRow(null)}
          columns={_tableColumns}
          getBinaryFileName={(column) =>
            getBinaryFileName(currentActiveRow, column)
          }
        />
      )}
      {rowToEdit && (
        <EditRowDialog
          source={source}
          table={table}
          row={rowToEdit}
          onClose={() => setRowToEdit(null)}
          onSaved={onRowEdited}
        />
      )}
    </>
  );
};
