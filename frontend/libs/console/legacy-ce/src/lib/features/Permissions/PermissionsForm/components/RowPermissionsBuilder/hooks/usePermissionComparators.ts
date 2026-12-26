import { useMemo } from 'react';
import { useIntrospectSchema } from '@hasura/metadata/api';
import { comparatorsFromSchema } from '../components/utils/comparatorsFromSchema';

export function usePermissionComparatorsQuery() {
  const {
    data: schema,
    isLoading,
    isError,
    error,
    refetch,
  } = useIntrospectSchema();
  // walks every type of the schema, so only once per schema
  const comparators = useMemo(
    () => (schema ? comparatorsFromSchema(schema) : {}),
    [schema],
  );

  return {
    comparators,
    isLoading,
    isError,
    error,
    refetch,
  };
}

export function usePermissionComparators() {
  return usePermissionComparatorsQuery().comparators;
}
