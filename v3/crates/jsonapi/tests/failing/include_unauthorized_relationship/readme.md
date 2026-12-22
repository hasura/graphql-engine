# Security regression: JSON:API relationship traversal ignores mapped-field permissions

These tests verify authorization parity between GraphQL and JSON:API when
traversing relationships via `include`.

## GraphQL behaviour (expected)

In `crates/graphql/schema/src/permissions.rs`, GraphQL only exposes a
relationship to a role if the role has output-field permission on every mapped
join field:

- **Model relationships** (`get_model_relationship_namespace_annotations`):
  requires output-field permission on every mapped **source** field and every
  mapped **target** model field, in addition to target model select permission.
- **Command relationships** (`get_command_relationship_namespace_annotations`):
  requires output-field permission on every mapped **source** field, in addition
  to target command execution permission.

## Cases covered

Role `user_hidden_rel_fields` in `tests/static/metadata.json` has select /
execute permission on both sides of each relationship, but lacks output-field
permission on one mapped join field:

1. `local_model_hidden_source_field/Album.txt` — `Album` -> `Artist` via
   `Album.Artist` (`Album.ArtistId -> Artist.ArtistId`), where `Album.ArtistId`
   is hidden from `user_hidden_rel_fields`.
2. `local_model_hidden_target_field/Artist.txt` — `Artist` -> `Album` via
   `Artist.Albums` (`Artist.ArtistId -> Album.ArtistId`), where `Album.ArtistId`
   is hidden from `user_hidden_rel_fields`.
3. `remote_model_hidden_target_field/Authors.txt` — `Authors` (`db`) ->
   `ArticlesRemote` (`db_remote`) via `Author.articles_remote`
   (`Author.author_id -> Article.author_id`), where `Article.author_id` is
   hidden from `user_hidden_rel_fields`.
4. `local_command_hidden_source_field/Actors.txt` — `Actors` ->
   `get_movie_by_id` via `actor.MovieFromCommand` (`actor.movie_id -> id`),
   where `actor.movie_id` is hidden from `user_hidden_rel_fields`.

## The fix

- `crates/jsonapi/src/catalog/object_types.rs` (`build_object_type`) now checks
  target model select / command execution permissions and mapped source/target
  output-field permissions before exposing a relationship in the JSON:API
  catalog and generated OpenAPI schema.
- `crates/plan/src/metadata_accessor.rs` (`get_output_object_type`) enforces the
  same mapped source/target output-field permission check in the shared planner
  used across frontends.

Each snapshot in this directory now records
`Err(BadRequest("Relationship ... not found"))` instead of leaking related
records, and the unauthorized relationships are omitted from
`generated_openapi_for_role_user_hidden_rel_fields.snap`.
