import React from 'react';
import { Table as ThemeTable } from '@radix-ui/themes';

export type TableProps = ThemeTable.RootProps;
export type BodyProps = ThemeTable.BodyProps;
export type RowProps = ThemeTable.RowProps;
export type CellProps = ThemeTable.CellProps;
export type ColumnHeaderCellProps = ThemeTable.ColumnHeaderCellProps;
export type TableHeaderProps = ThemeTable.HeaderProps;
export type RowHeaderCellProps = ThemeTable.RowHeaderCellProps;

/**
 * Default to compact `size="1"` across the console for dense, scannable data
 * tables matching the legacy console density; callers can still pass `size`.
 */
const TableRoot = React.forwardRef<HTMLDivElement, TableProps>(
  ({ size = '1', ...props }, ref) => (
    <ThemeTable.Root ref={ref} size={size} {...props} />
  ),
);
TableRoot.displayName = 'Table.Root';

export const Table = {
  Root: TableRoot,
  Header: ThemeTable.Header,
  Body: ThemeTable.Body,
  Row: ThemeTable.Row,
  Cell: ThemeTable.Cell,
  ColumnHeaderCell: ThemeTable.ColumnHeaderCell,
  RowHeaderCell: ThemeTable.RowHeaderCell,
};
