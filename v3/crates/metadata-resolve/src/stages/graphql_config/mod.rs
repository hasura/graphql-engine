//! This is where we will resolve graphql configuration

mod error;
mod types;

use std::collections::HashSet;
use std::sync::OnceLock;

use graphql_types as ast;
use open_dds::accessor::QualifiedObject;
use open_dds::graphql_config::{self, GraphqlIntrospectionConfig, OrderByDirection};
use open_dds::types::{GraphQlFieldName, GraphQlTypeName};

use crate::helpers::types::mk_name;
pub use error::GraphqlConfigError;
pub use types::{
    AggregateGraphqlConfig, FilterInputGraphqlConfig, FilterInputOperatorNames,
    GlobalGraphqlConfig, GraphqlConfig, GraphqlTypeNames, IntrospectionPolicy,
    MultipleOrderByInputObjectFields, OrderByInputGraphqlConfig, QueryGraphqlConfig,
};

/// Resolve and validate the GraphQL configuration.
/// For example, make sure all names are valid GraphQL names.
///
/// `GraphqlConfig` is an optional metadata object introduced in V2 metadata
/// that is associated with the flag `require_graphql_config`. This is done
/// to ensure that we still accept older metadata which did not have this
/// object present.
///
/// The logic to generate a new GraphqlConfig object is as follows:
/// If `graphql_config` metadata object is present use that object
/// If it is not present,
///     * check if the `require_graphql_config` flag is set (which means
///       that that object is mandatory) throw an error
///     * if the flag is not set, use the fallback object
pub fn resolve(
    graphql_configs: &Vec<QualifiedObject<graphql_config::GraphqlConfig>>,
    flags: &open_dds::flags::OpenDdFlags,
) -> Result<GraphqlConfig, GraphqlConfigError> {
    if graphql_configs.is_empty() {
        if flags.contains(open_dds::flags::Flag::RequireGraphqlConfig) {
            return Err(GraphqlConfigError::MissingGraphqlConfig);
        }
        resolve_graphql_config(fallback_graphql_config(), flags)
    } else {
        match graphql_configs.as_slice() {
            // There should only be one graphql config in supergraph
            // Because this config can only be defined in once in a supergraph, it doesn't actually
            // matter which subgraph defines it: the outcome will be the same.
            [graphql_config] => resolve_graphql_config(&graphql_config.object, flags),
            _ => Err(GraphqlConfigError::MultipleGraphqlConfigDefinition),
        }
    }
}

/// Resolve and validate the GraphQL configuration.
/// For example, make sure all names are valid GraphQL names.
pub fn resolve_graphql_config(
    graphql_config: &open_dds::graphql_config::GraphqlConfig,
    flags: &open_dds::flags::OpenDdFlags,
) -> Result<GraphqlConfig, GraphqlConfigError> {
    match graphql_config {
        open_dds::graphql_config::GraphqlConfig::V1(graphql_config_metadata) => {
            let arguments_field_name = graphql_config_metadata
                .query
                .arguments_input
                .as_ref()
                .map(|arguments_input| mk_name(arguments_input.field_name.as_str()))
                .transpose()?;

            let limit_field_name = graphql_config_metadata
                .query
                .limit_input
                .as_ref()
                .map(|limit_input| mk_name(limit_input.field_name.as_str()))
                .transpose()?;

            let offset_field_name = graphql_config_metadata
                .query
                .offset_input
                .as_ref()
                .map(|offset_input| mk_name(offset_input.field_name.as_str()))
                .transpose()?;

            let filter_input_config = match &graphql_config_metadata.query.filter_input {
                Some(filter_input) => Some(FilterInputGraphqlConfig {
                    where_field_name: mk_name(filter_input.field_name.as_str())?,
                    operator_names: FilterInputOperatorNames {
                        and: mk_name(filter_input.operator_names.and.as_str())?,
                        or: mk_name(filter_input.operator_names.or.as_str())?,
                        not: mk_name(filter_input.operator_names.not.as_str())?,
                        is_null: mk_name(filter_input.operator_names.is_null.as_str())?,
                    },
                }),
                None => None,
            };

            let order_by_field_name = graphql_config_metadata
                .query
                .order_by_input
                .as_ref()
                .map(|order_by_input| mk_name(order_by_input.field_name.as_str()))
                .transpose()?;

            let query_root_type_name = ast::TypeName(mk_name(
                graphql_config_metadata
                    .query
                    .root_operation_type_name
                    .as_str(),
            )?);
            let mutation_root_type_name = ast::TypeName(mk_name(
                graphql_config_metadata
                    .mutation
                    .root_operation_type_name
                    .as_str(),
            )?);
            let subscription_root_type_name = graphql_config_metadata
                .subscription
                .as_ref()
                .map(|subscription_config| {
                    Ok(ast::TypeName(mk_name(
                        subscription_config.root_operation_type_name.as_str(),
                    )?))
                })
                .transpose()?;

            let order_by_input = match &graphql_config_metadata.query.order_by_input {
                None => None,
                Some(order_by_input) => {
                    let order_by_enum_type_name = match order_by_input.enum_type_names.as_slice() {
                        [] => Err(GraphqlConfigError::MissingOrderByEnumTypeNamesInGraphqlConfig),
                        [order_by_enum_type] => Ok({
                            // TODO: Naveen: Currently we do not allow enabling a specific direction
                            // for orderableField. In future when we support this, we would like to
                            // build different enum types for different variations of directions.
                            let input_directions = order_by_enum_type
                                .directions
                                .iter()
                                .copied()
                                .collect::<HashSet<_>>();
                            if input_directions
                                == HashSet::from([OrderByDirection::Asc, OrderByDirection::Desc])
                            {
                                mk_name(order_by_enum_type.type_name.as_str())
                            } else {
                                let invalid_directions = order_by_enum_type
                                    .directions
                                    .iter()
                                    .map(std::string::ToString::to_string)
                                    .collect::<Vec<_>>()
                                    .join(",");
                                Err(GraphqlConfigError::InvalidOrderByDirection {
                                    directions: invalid_directions,
                                })
                            }
                        }),
                        _ => Err(GraphqlConfigError::MultipleOrderByEnumTypeNamesInGraphqlConfig),
                    }?;

                    Some(OrderByInputGraphqlConfig {
                        asc_direction_field_value: mk_name(
                            order_by_input.enum_direction_values.asc.as_str(),
                        )?,
                        desc_direction_field_value: mk_name(
                            order_by_input.enum_direction_values.desc.as_str(),
                        )?,
                        enum_type_name: ast::TypeName(order_by_enum_type_name?),
                    })
                }
            };

            let aggregate_config = graphql_config_metadata
                .query
                .aggregate
                .as_ref()
                .map(|aggregate_config| -> Result<_, GraphqlConfigError> {
                    Ok(AggregateGraphqlConfig {
                        filter_input_field_name: mk_name(
                            aggregate_config.filter_input_field_name.as_str(),
                        )?,
                        count_field_name: mk_name(aggregate_config.count_field_name.as_str())?,
                        count_distinct_field_name: mk_name(
                            aggregate_config.count_distinct_field_name.as_str(),
                        )?,
                    })
                })
                .transpose()?;

            let enable_apollo_federation_fields = graphql_config_metadata
                .apollo_federation
                .as_ref()
                .is_some_and(|federation_config| federation_config.enable_root_fields);

            let introspection_policy = match &graphql_config_metadata.introspection {
                GraphqlIntrospectionConfig::AllRoles(_) => IntrospectionPolicy::EnabledForAll,
                GraphqlIntrospectionConfig::ListedRolesOnly(config) => {
                    IntrospectionPolicy::EnabledOnlyForRoles(config.roles.as_slice().to_vec())
                }
                GraphqlIntrospectionConfig::Disabled(_) => IntrospectionPolicy::Disabled,
            };

            if !introspection_policy.is_enabled_for_all() && enable_apollo_federation_fields {
                return Err(GraphqlConfigError::IntrospectionDisabledWithApolloFederation);
            }

            Ok(GraphqlConfig {
                query: QueryGraphqlConfig {
                    arguments_field_name,
                    limit_field_name,
                    offset_field_name,
                    filter_input_config,
                    order_by_field_name,
                    aggregate_config,
                },
                global: GlobalGraphqlConfig {
                    query_root_type_name,
                    mutation_root_type_name,
                    subscription_root_type_name,
                    order_by_input,
                    enable_apollo_federation_fields,
                    introspection_policy,
                    bypass_relation_comparisons_ndc_capability: flags
                        .contains(open_dds::flags::Flag::BypassRelationComparisonsNdcCapability),
                    propagate_boolean_expression_deprecation_status: flags.contains(
                        open_dds::flags::Flag::PropagateBooleanExpressionDeprecationStatus,
                    ),
                    multiple_order_by_input_object_fields: if flags.contains(
                        open_dds::flags::Flag::DisallowMultipleInputObjectFieldsInGraphqlOrderBy,
                    ) {
                        MultipleOrderByInputObjectFields::Disallow
                    } else {
                        MultipleOrderByInputObjectFields::Allow
                    },
                },
            })
        }
    }
}

fn fallback_graphql_config() -> &'static graphql_config::GraphqlConfig {
    static CELL: OnceLock<graphql_config::GraphqlConfig> = OnceLock::new();
    CELL.get_or_init(|| {
        graphql_config::GraphqlConfig::V1(graphql_config::GraphqlConfigV1 {
            query: graphql_config::QueryGraphqlConfig {
                root_operation_type_name: GraphQlTypeName::from("Query"),
                arguments_input: Some(graphql_config::ArgumentsInputGraphqlConfig {
                    field_name: GraphQlFieldName::from("args"),
                }),
                limit_input: Some(graphql_config::LimitInputGraphqlConfig {
                    field_name: GraphQlFieldName::from("limit"),
                }),
                offset_input: Some(graphql_config::OffsetInputGraphqlConfig {
                    field_name: GraphQlFieldName::from("offset"),
                }),
                filter_input: Some(graphql_config::FilterInputGraphqlConfig {
                    field_name: GraphQlFieldName::from("where"),
                    operator_names: graphql_config::FilterInputOperatorNames {
                        and: GraphQlFieldName::from("_and"),
                        or: GraphQlFieldName::from("_or"),
                        not: GraphQlFieldName::from("_not"),
                        is_null: GraphQlFieldName::from("_is_null"),
                    },
                }),
                order_by_input: Some(graphql_config::OrderByInputGraphqlConfig {
                    field_name: GraphQlFieldName::from("order_by"),
                    enum_direction_values: graphql_config::OrderByDirectionValues {
                        asc: GraphQlFieldName::from("Asc"),
                        desc: GraphQlFieldName::from("Desc"),
                    },
                    enum_type_names: vec![graphql_config::OrderByEnumTypeName {
                        type_name: GraphQlTypeName::from("order_by"),
                        directions: vec![
                            graphql_config::OrderByDirection::Asc,
                            graphql_config::OrderByDirection::Desc,
                        ],
                    }],
                }),
                aggregate: Some(graphql_config::AggregateGraphqlConfig {
                    filter_input_field_name: GraphQlFieldName::from("filter_input"),
                    count_field_name: GraphQlFieldName::from("_count"),
                    count_distinct_field_name: GraphQlFieldName::from("_count_distinct"),
                }),
            },
            mutation: graphql_config::MutationGraphqlConfig {
                root_operation_type_name: GraphQlTypeName::from("Mutation"),
            },
            subscription: None,
            apollo_federation: None,
            introspection: GraphqlIntrospectionConfig::default(),
        })
    })
}

#[cfg(test)]
mod introspection_tests {
    use super::*;
    use open_dds::permissions::Role;
    use open_dds::traits::{OpenDd, OpenDdDeserializeError};
    use serde_json::{Value, json};

    fn config(introspection: Option<Value>, federation: bool) -> Value {
        let mut definition = json!({
            "query": {"rootOperationTypeName": "Query"},
            "mutation": {"rootOperationTypeName": "Mutation"},
            "apolloFederation": {"enableRootFields": federation}
        });
        if let Some(value) = introspection {
            definition["introspection"] = value;
        }
        json!({"version": "v1", "definition": definition})
    }

    fn parse(value: Value) -> Result<graphql_config::GraphqlConfig, OpenDdDeserializeError> {
        OpenDd::deserialize(value, jsonpath::JSONPath::new())
    }

    #[test]
    fn introspection_policy_metadata_modes_and_roundtrip() {
        let flags = open_dds::flags::OpenDdFlags::default();
        for (value, expected) in [
            (None, IntrospectionPolicy::EnabledForAll),
            (
                Some(json!({"mode":"allRoles"})),
                IntrospectionPolicy::EnabledForAll,
            ),
            (
                Some(json!({"mode":"disabled"})),
                IntrospectionPolicy::Disabled,
            ),
            (
                Some(json!({"mode":"listedRolesOnly", "roles":["developer"]})),
                IntrospectionPolicy::EnabledOnlyForRoles(vec![Role::new("developer")]),
            ),
        ] {
            let raw = parse(config(value.clone(), false)).unwrap();
            let resolved = resolve_graphql_config(&raw, &flags).unwrap().global;
            assert_eq!(resolved.introspection_policy, expected);

            let raw_json = serde_json::to_value(&raw).unwrap();
            assert_eq!(
                raw_json["definition"].get("introspection"),
                value.as_ref().filter(|_| !expected.is_enabled_for_all())
            );
            assert_eq!(parse(raw_json).unwrap(), raw);

            let resolved_json = serde_json::to_value(&resolved).unwrap();
            assert_eq!(
                resolved_json.get("introspection_policy").is_none(),
                expected.is_enabled_for_all()
            );
            assert_eq!(
                serde_json::from_value::<GlobalGraphqlConfig>(resolved_json).unwrap(),
                resolved
            );
        }
        assert_eq!(
            resolve(&vec![], &flags)
                .unwrap()
                .global
                .introspection_policy,
            IntrospectionPolicy::EnabledForAll
        );
    }

    #[test]
    fn introspection_policy_uses_effective_role_allow_list() {
        // Listed roles need no separate metadata declarations, and names match exactly.
        let raw = parse(config(
            Some(json!({"mode":"listedRolesOnly", "roles":["developer", "Admin", "unconfigured"]})),
            false,
        ))
        .unwrap();
        let resolved = resolve_graphql_config(&raw, &open_dds::flags::OpenDdFlags::default())
            .unwrap()
            .global;
        for (role, blocked) in [
            ("developer", false),
            ("Admin", false),
            ("unconfigured", false),
            ("admin", true),
            ("viewer", true),
        ] {
            assert_eq!(
                resolved.introspection_disabled_for(&Role::new(role)),
                blocked,
                "role: {role}"
            );
        }
    }

    #[test]
    fn introspection_policy_rejects_invalid_modes_and_fields() {
        for value in [
            Value::Null,
            json!(false),
            json!("disabled"),
            json!([]),
            json!({}),
            json!({"roles":["developer"]}),
            json!({"mode":null}),
            json!({"mode":"allowOnly"}),
            json!({"mode":"disabled", "roles":[]}),
            json!({"mode":"allRoles", "roles":["developer"]}),
            json!({"mode":"allRoles", "extra":false}),
            json!({"mode":"listedRolesOnly"}),
            json!({"mode":"listedRolesOnly", "roles":null}),
            json!({"mode":"listedRolesOnly", "roles":"developer"}),
            json!({"mode":"listedRolesOnly", "roles":[42]}),
            json!({"mode":"listedRolesOnly", "roles":[]}),
        ] {
            let result = parse(config(Some(value.clone()), false));
            assert!(result.is_err(), "unexpectedly accepted: {value}");
        }

        let empty = parse(config(
            Some(json!({"mode":"listedRolesOnly", "roles":[]})),
            false,
        ))
        .unwrap_err();
        assert_eq!(
            empty.path,
            jsonpath::JSONPath::new_key("definition")
                .append_key("introspection".to_owned())
                .append_key("roles".to_owned())
        );
        assert!(
            empty
                .to_string()
                .contains("expected at least one role for listedRolesOnly")
        );
    }

    #[test]
    fn introspection_policy_rejects_superseded_fields() {
        for (field, value) in [
            ("disableIntrospection", json!(true)),
            ("introspectionAllowedRoles", json!(["developer"])),
        ] {
            for policy in [None, Some(json!({"mode":"allRoles"}))] {
                let mut raw = config(policy, false);
                raw["definition"][field] = value.clone();
                let error = parse(raw).unwrap_err();
                assert!(error.to_string().contains(field));
            }
        }
    }

    #[test]
    fn introspection_policy_rejects_federation_with_restricted_modes() {
        let flags = open_dds::flags::OpenDdFlags::default();
        for restricted in [
            json!({"mode":"disabled"}),
            json!({"mode":"listedRolesOnly", "roles":["admin"]}),
        ] {
            let raw = parse(config(Some(restricted), true)).unwrap();
            assert!(matches!(
                resolve_graphql_config(&raw, &flags),
                Err(GraphqlConfigError::IntrospectionDisabledWithApolloFederation)
            ));
        }
        for enabled in [None, Some(json!({"mode":"allRoles"}))] {
            let raw = parse(config(enabled, true)).unwrap();
            assert!(
                resolve_graphql_config(&raw, &flags)
                    .unwrap()
                    .global
                    .enable_apollo_federation_fields
            );
        }
    }
}
