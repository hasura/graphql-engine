use super::error::GraphqlConfigError;
use graphql_types as ast;
use open_dds::permissions::Role;
use serde::{Deserialize, Serialize};
use std::collections::BTreeSet;

#[derive(Serialize, Deserialize, Clone, Debug, PartialEq)]
pub struct GraphqlConfig {
    // The graphql configuration that needs to be applied to each model, depending on it's conditions
    pub query: QueryGraphqlConfig,
    // The grapqhl configuration that is global across the schema
    pub global: GlobalGraphqlConfig,
}

#[derive(Serialize, Deserialize, Clone, Debug, PartialEq)]
pub struct GlobalGraphqlConfig {
    pub query_root_type_name: ast::TypeName,
    pub mutation_root_type_name: ast::TypeName,
    pub subscription_root_type_name: Option<ast::TypeName>,
    pub order_by_input: Option<OrderByInputGraphqlConfig>,
    pub enable_apollo_federation_fields: bool,
    /// Runtime-only policy; internal schema generation must remain available.
    #[serde(
        default,
        skip_serializing_if = "IntrospectionPolicy::is_enabled_for_all"
    )]
    pub introspection_policy: IntrospectionPolicy,
    pub bypass_relation_comparisons_ndc_capability: bool,
    pub propagate_boolean_expression_deprecation_status: bool,
    pub multiple_order_by_input_object_fields: MultipleOrderByInputObjectFields,
}

impl GlobalGraphqlConfig {
    /// Whether runtime schema introspection is disabled for the authenticated session role.
    pub fn introspection_disabled_for(&self, role: &Role) -> bool {
        match &self.introspection_policy {
            IntrospectionPolicy::EnabledForAll => false,
            IntrospectionPolicy::Disabled => true,
            IntrospectionPolicy::EnabledOnlyForRoles(roles) => !roles.contains(role),
        }
    }
}

#[derive(Serialize, Deserialize, Clone, Debug, Default, PartialEq, Eq)]
pub enum IntrospectionPolicy {
    #[default]
    EnabledForAll,
    EnabledOnlyForRoles(Vec<Role>),
    Disabled,
}

impl IntrospectionPolicy {
    pub(super) fn is_enabled_for_all(&self) -> bool {
        matches!(self, Self::EnabledForAll)
    }
}

#[derive(Debug, Copy, Clone, Eq, PartialEq, Serialize, Deserialize)]
pub enum MultipleOrderByInputObjectFields {
    /// Legacy behaviour
    Allow,

    /// Queries should reject input objects with multiple properties specified
    /// in a GraphQL query's order_by.
    /// For example: 'order_by: { name: asc, id: asc }' is invalid.
    /// Instead 'order_by: [{ name: asc }, { id: asc }]' should be used.
    /// Also, nested arrays are not allowed. For example:
    /// 'order_by: { nested: [ { name: asc }, { id: asc } ] }` is invalid.`
    Disallow,
}

#[derive(Serialize, Deserialize, Clone, Debug, PartialEq, Eq)]
pub struct OrderByInputGraphqlConfig {
    pub asc_direction_field_value: ast::Name,
    pub desc_direction_field_value: ast::Name,
    pub enum_type_name: ast::TypeName,
}

#[derive(Serialize, Deserialize, Clone, Debug, PartialEq)]
pub struct QueryGraphqlConfig {
    pub arguments_field_name: Option<ast::Name>,
    pub limit_field_name: Option<ast::Name>,
    pub offset_field_name: Option<ast::Name>,
    pub filter_input_config: Option<FilterInputGraphqlConfig>,
    pub order_by_field_name: Option<ast::Name>,
    pub aggregate_config: Option<AggregateGraphqlConfig>,
}

#[derive(Serialize, Deserialize, Clone, Debug, PartialEq)]

pub struct FilterInputGraphqlConfig {
    pub where_field_name: ast::Name,
    pub operator_names: FilterInputOperatorNames,
}

#[derive(Serialize, Deserialize, Clone, Debug, PartialEq)]
pub struct FilterInputOperatorNames {
    pub and: ast::Name,
    pub or: ast::Name,
    pub not: ast::Name,
    pub is_null: ast::Name,
}

#[derive(Serialize, Deserialize, Clone, Debug, PartialEq)]
pub struct AggregateGraphqlConfig {
    pub filter_input_field_name: ast::Name,
    pub count_field_name: ast::Name,
    pub count_distinct_field_name: ast::Name,
}

pub struct GraphqlTypeNames {
    type_names: BTreeSet<ast::TypeName>,
}

impl GraphqlTypeNames {
    pub fn new() -> Self {
        GraphqlTypeNames {
            type_names: BTreeSet::new(),
        }
    }

    /// try to add `new_graphql_type` to `existing_graphql_types`, returning an error
    /// if there is a name conflict
    pub fn store(
        &mut self,
        new_graphql_type_name: Option<&ast::TypeName>,
    ) -> Result<(), GraphqlConfigError> {
        if let Some(new_graphql_type_name) = new_graphql_type_name {
            // Fail on conflicting graphql type names
            if !(self.type_names.insert(new_graphql_type_name.clone())) {
                return Err(GraphqlConfigError::ConflictingGraphQlType {
                    graphql_type_name: new_graphql_type_name.clone(),
                });
            }
        }
        Ok(())
    }
}
