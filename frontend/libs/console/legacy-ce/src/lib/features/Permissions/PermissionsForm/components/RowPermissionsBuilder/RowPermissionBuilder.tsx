import { Metadata, Source, Table } from '@hasura/shared/types';
import { useFormContext, useWatch } from 'react-hook-form';
import { useCallback, useEffect, useMemo, useState } from 'react';
import { Permissions, Relationships, RowPermissionsInput } from './components';
import { usePermissionTables } from './hooks/usePermissionTables';
import { usePermissionComparatorsQuery } from './hooks/usePermissionComparators';
import {
  collectReferencedTables,
  getNewExistsTablesToLoad,
  getNewTablesToLoad,
} from './utils/relationships';
import { Button, IndicatorCard, Text } from '@hasura/shared/ui';
import { Flex, Spinner } from '@radix-ui/themes';
import { areTablesEqual } from '@hasura/metadata/helpers';

interface Props {
  permissionsKey: 'check' | 'filter';
  table: Table;
  source: Source;
  metadata: Metadata['metadata'];
  /** Notifies the enclosing form while initial select options are still hydrating. */
  onOptionsLoadingChange?: (isLoading: boolean) => void;
}

export const RowPermissionBuilder = ({
  permissionsKey,
  table,
  source,
  metadata,
  onOptionsLoadingChange,
}: Props) => {
  const { setValue } = useFormContext();

  // by watching the top level of nesting we can get the values for the whole builder
  // this value will always be 'filter' or 'check' depending on the query type.
  // `useWatch` re-renders only the builder on a change, whereas `watch` would
  // re-render the whole permissions form on every keystroke
  const value = useWatch({ name: permissionsKey });
  const unfinishedGroupPaths = useWatch({
    name: `${permissionsKey}UnfinishedGroupPaths`,
  });

  // Pre-seed every table statically referenced by the initial permission filter
  // (metadata relationships + `_exists._table`) so they fetch in parallel on
  // mount rather than cascading one render effect at a time.
  const initialTablesToLoad = useMemo(
    () =>
      collectReferencedTables({
        permissions: value,
        metadata,
        source: source.name,
        table,
      }),
    // Only seed from the mount snapshot; subsequent edits queue via effects/callbacks.
    // eslint-disable-next-line react-hooks/exhaustive-deps
    [],
  );

  const {
    tables,
    isLoading: isInitialTablesLoading,
    isFetching: isTablesFetching,
    isPlaceholderData,
    isError: isTablesError,
    refetch: refetchTables,
    tablesToLoad,
    setTablesToLoad,
  } = usePermissionTables({
    source,
    table,
    metadata,
    initialTablesToLoad,
  });

  const {
    comparators,
    isLoading: isComparatorsLoading,
    isError: isComparatorsError,
    refetch: refetchComparators,
  } = usePermissionComparatorsQuery();

  // Track whether initial hydration has completed at least once. While hydrating
  // on open, we lock editing in the builder and disable Save so users cannot
  // interact with half-loaded `-` dropdowns. Once hydrated, picking a new
  // relationship later keeps the builder interactive (using `keepPreviousData`
  // + inline select loading indicators) instead of re-locking the whole form.
  const [hasHydratedInitialOptions, setHasHydratedInitialOptions] =
    useState(false);

  // Track whether all tables queued during initial hydration have finished
  // loading (including any FK-backed relationships discovered after the first
  // batch). A table is considered still pending if it is queued in
  // `tablesToLoad` or if the query is currently loading/fetching placeholder data.
  const isAnyQueuedTablePending = useMemo(() => {
    if (isInitialTablesLoading || isPlaceholderData || isTablesFetching) {
      return true;
    }
    return tablesToLoad.some((queued) => {
      const loaded = tables.find(
        (t) =>
          t.dataSource?.name === queued.source &&
          areTablesEqual(t.table, queued.table),
      );
      return !loaded;
    });
  }, [
    isInitialTablesLoading,
    isPlaceholderData,
    isTablesFetching,
    tablesToLoad,
    tables,
  ]);

  const hasIntrospectionError = isTablesError || isComparatorsError;

  // An `_exists` operator references its table through `_table` rather than a
  // relationship, so it is never queued by the relationship loader below. Queue
  // those tables here so their columns are introspected and the `_where`
  // conditions render instead of showing blank operators.
  const pendingExistsTables = useMemo(
    () =>
      getNewExistsTablesToLoad({
        permissions: value,
        tablesToLoad,
        source: source.name,
      }),
    [value, tablesToLoad, source.name],
  );

  useEffect(() => {
    if (pendingExistsTables.length === 0) {
      return;
    }
    setTablesToLoad((previousTablesToLoad) => {
      const tablesToAdd = getNewExistsTablesToLoad({
        permissions: value,
        tablesToLoad: previousTablesToLoad,
        source: source.name,
      });

      return tablesToAdd.length > 0
        ? [...previousTablesToLoad, ...tablesToAdd]
        : previousTablesToLoad;
    });
  }, [pendingExistsTables.length, value, source.name, setTablesToLoad]);

  // stable, as every table of the builder loads the tables of its
  // relationships whenever this changes
  const onLoadRelationships = useCallback(
    (relationships: Relationships) =>
      setTablesToLoad((previousTablesToLoad) => {
        const tablesToAdd = getNewTablesToLoad({
          relationships,
          tablesToLoad: previousTablesToLoad,
        });

        return tablesToAdd.length > 0
          ? [...previousTablesToLoad, ...tablesToAdd]
          : previousTablesToLoad;
      }),
    [setTablesToLoad],
  );

  // Mark initial hydration complete once tables, comparators, and any queued
  // `_exists` tables are settled (or if an error occurred so the user can retry
  // or switch to JSON mode). Using React's "adjusting state while rendering"
  // pattern keeps the transition synchronous without cascading effect renders.
  const hydrationPending =
    !hasIntrospectionError &&
    (isAnyQueuedTablePending ||
      isComparatorsLoading ||
      pendingExistsTables.length > 0);

  if (!hasHydratedInitialOptions && !hydrationPending) {
    setHasHydratedInitialOptions(true);
  }

  const isHydratingInitialOptions =
    !hasHydratedInitialOptions && !hasIntrospectionError;

  // Report loading state to the enclosing PermissionsFormComponent so it can
  // lock the Save button while initial options hydrate (and release it on
  // unmount, e.g. when the user switches to "Without any checks").
  useEffect(() => {
    onOptionsLoadingChange?.(isHydratingInitialOptions);
    return () => {
      onOptionsLoadingChange?.(false);
    };
  }, [onOptionsLoadingChange, isHydratingInitialOptions]);

  const onPermissionsChange = useCallback(
    (permissions: Permissions) => setValue(permissionsKey, permissions),
    [setValue, permissionsKey],
  );
  const onUnfinishedGroupsChange = useCallback(
    (paths: string[][]) =>
      setValue(`${permissionsKey}UnfinishedGroupPaths`, paths),
    [setValue, permissionsKey],
  );

  const handleRetry = () => {
    if (isTablesError) {
      void refetchTables();
    }
    if (isComparatorsError) {
      void refetchComparators();
    }
  };

  return (
    <div
      data-testid="row-permission-builder"
      data-state={JSON.stringify(value)}
      aria-busy={isHydratingInitialOptions}
    >
      {hasIntrospectionError && (
        <div className="mb-3">
          <IndicatorCard
            status="negative"
            headline="Failed to load permission options"
            showIcon
          >
            <Flex align="center" justify="between" gap="3" wrap="wrap">
              <Text>
                Some table columns, relationships, or operators could not be
                loaded. You can retry or switch to JSON mode to edit directly.
              </Text>
              <Button size="1" type="button" onClick={handleRetry}>
                Retry
              </Button>
            </Flex>
          </IndicatorCard>
        </div>
      )}
      {isHydratingInitialOptions && (
        <Flex
          align="center"
          gap="2"
          className="mb-2"
          role="status"
          aria-live="polite"
          data-testid="row-permission-builder-loading-banner"
        >
          <Spinner size="1" />
          <Text size="2" color="gray">
            Loading tables, relationships, and operators…
          </Text>
        </Flex>
      )}
      <RowPermissionsInput
        isLoading={isHydratingInitialOptions}
        isFetchingRelatedTables={
          hasHydratedInitialOptions && (isTablesFetching || isPlaceholderData)
        }
        onPermissionsChange={onPermissionsChange}
        onUnfinishedGroupsChange={onUnfinishedGroupsChange}
        unfinishedGroupPaths={unfinishedGroupPaths}
        onLoadRelationships={onLoadRelationships}
        table={table}
        source={source.name}
        tables={tables}
        logicalModel={undefined}
        logicalModels={[]}
        permissions={value}
        comparators={comparators}
      />
    </div>
  );
};
