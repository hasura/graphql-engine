import { pruneUnfinishedPermissionGroups } from './pruneUnfinishedPermissionGroups';

describe('pruneUnfinishedPermissionGroups', () => {
  const draft = { _and: [] };
  const valid = { id: { _eq: 'approved' } };
  const table = { schema: 'public', name: 'album' };

  it('removes newly empty nested wrappers rather than negating a synthetic truth value', () => {
    const rule = { _or: [{ _not: { child: draft } }, valid] };
    expect(
      pruneUnfinishedPermissionGroups(rule, [
        ['_or', '0', '_not', 'child', '_and'],
      ]),
    ).toEqual({ _or: [valid] });
  });

  it('removes an exists clause when its whole where expression was a draft', () => {
    const rule = {
      _and: [{ _exists: { _table: table, _where: draft } }, valid],
    };
    expect(
      pruneUnfinishedPermissionGroups(rule, [
        ['_and', '0', '_exists', '_where', '_and'],
      ]),
    ).toEqual({ _and: [valid] });
  });

  it('keeps explicit empty where expressions and JSON values', () => {
    const exists = { _exists: { _table: table, _where: {} } };
    const json = { details: { _contains: { _and: [] } } };
    expect(
      pruneUnfinishedPermissionGroups({ _or: [exists, json, draft] }, [
        ['_or', '2', '_and'],
      ]),
    ).toEqual({ _or: [exists, json] });
  });

  it('denies access if the last custom condition was an unfinished negated group', () => {
    expect(
      pruneUnfinishedPermissionGroups({ _not: draft }, [['_not', '_and']]),
    ).toEqual({ _or: [] });
  });
});
