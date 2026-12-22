import { isQueryOperation } from './utils';

describe('isQueryOperation', () => {
  it('returns true for anonymous and named queries', () => {
    expect(isQueryOperation('{ users { id } }')).toBe(true);
    expect(isQueryOperation('query { users { id } }')).toBe(true);
    expect(isQueryOperation('query{ users { id } }')).toBe(true);
    expect(isQueryOperation('query GetUsers { users { id } }')).toBe(true);
    expect(
      isQueryOperation('query($id: Int!) { users_by_pk(id: $id) { id } }'),
    ).toBe(true);
  });

  it('returns true for queries preceded by comments', () => {
    expect(
      isQueryOperation('# fetch all users\nquery GetUsers { users { id } }'),
    ).toBe(true);
  });

  it('returns false for mutations and subscriptions', () => {
    expect(
      isQueryOperation(
        'mutation InsertUser { insert_users_one(object: {}) { id } }',
      ),
    ).toBe(false);
    expect(
      isQueryOperation(
        'mutation { delete_users(where: {}) { affected_rows } }',
      ),
    ).toBe(false);
    expect(isQueryOperation('subscription WatchUsers { users { id } }')).toBe(
      false,
    );
  });

  it('respects operationName in multi-operation documents', () => {
    const doc = `
      query GetUsers { users { id } }
      mutation UpdateUser { update_users(where: {}, _set: {}) { affected_rows } }
    `;
    expect(isQueryOperation(doc, 'GetUsers')).toBe(true);
    expect(isQueryOperation(doc, 'UpdateUser')).toBe(false);
    expect(isQueryOperation(doc)).toBe(false);
  });

  it('returns false for empty or invalid GraphQL documents', () => {
    expect(isQueryOperation('')).toBe(false);
    expect(isQueryOperation('   ')).toBe(false);
    expect(isQueryOperation('not valid graphql {')).toBe(false);
  });
});
