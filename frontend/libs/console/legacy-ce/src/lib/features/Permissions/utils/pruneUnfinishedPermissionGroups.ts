// Only prune paths explicitly marked by the visual editor. An unmarked empty
// object or array can have meaning in a permission or a JSON comparison.
export function pruneUnfinishedPermissionGroups<T>(
  permission: T,
  paths: string[][] = [],
): T | { _or: [] } {
  if (!paths.length) return permission;

  const omitted = Symbol('unfinished permission');
  const prune = (
    value: unknown,
    candidates: string[][],
    parentKey?: string,
  ): unknown => {
    if (!candidates.length) return value;
    if (
      Array.isArray(value) &&
      value.length === 0 &&
      candidates.some((path) => path.length === 0)
    ) {
      return omitted;
    }
    if (!value || typeof value !== 'object') return value;

    let changed = false;
    const kept = Object.entries(value).flatMap(([key, child]) => {
      const remaining = candidates
        .filter(([segment]) => segment === key)
        .map((path) => path.slice(1));
      const next = prune(child, remaining, key);
      if (next !== child) changed = true;
      return next === omitted ? [] : [[key, next] as const];
    });
    if (!changed) return value;
    // Don't leave an empty wrapper or array operand behind after pruning.
    if (!kept.length) return omitted;
    // An _exists whose whole predicate was a draft is not a table-only check.
    if (
      (parentKey === '_exists' || parentKey === '$exists') &&
      Object.prototype.hasOwnProperty.call(value, '_where') &&
      !kept.some(([key]) => key === '_where')
    ) {
      return omitted;
    }
    return Array.isArray(value)
      ? kept.map(([, child]) => child)
      : Object.fromEntries(kept);
  };

  const result = prune(permission, paths);
  // An empty custom rule must not become an unrestricted permission.
  return result === omitted ? { _or: [] } : (result as T);
}
