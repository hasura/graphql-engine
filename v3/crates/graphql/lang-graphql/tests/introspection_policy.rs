use lang_graphql::{
    ast::common::Name,
    parser::Parser,
    validation::{self, Error},
};

fn check(query: &str, operation: Option<&str>) -> Result<(), Error> {
    let doc = Parser::new(query).parse_executable_document().unwrap();
    let name = operation.map(|s| s.parse::<Name>().unwrap());
    validation::check_introspection_disabled(&doc, name.as_ref())
}

#[test]
fn introspection_policy_rejects_schema_discovery() {
    for query in [
        "{ __schema { types { name } } }",
        r#"{ __type(name: "Query") { name } }"#,
        "{ hidden: __schema { types { name } } }",
        "{ ... on Query { __schema { types { name } } } }",
        "{ ... A } fragment A on Query { ... B } fragment B on Query { __type(name:\"Query\") { name } }",
        "{ __schema @skip(if:true) { types { name } } }",
        "{ ... A @include(if:false) } fragment A on Query { __schema { types { name } } }",
        "{ ordinary { id } __schema { types { name } } }",
        "mutation { __typename hidden: __schema { types { name } } }",
        "subscription { __type(name:\"Query\") { name } }",
    ] {
        assert!(
            matches!(check(query, None), Err(Error::IntrospectionDisabled)),
            "{query}"
        );
    }
}

#[test]
fn introspection_policy_preserves_typename_and_selected_operation() {
    for query in [
        "{ __typename }",
        "mutation { __typename }",
        "{ __schema: ordinary(arg:\"__type\") { __typename } }",
        "{ ordinary } fragment Unused on Query { __schema { types { name } } }",
        "{ ordinary } # __schema",
        "{ ... A ... A } fragment A on Query { __typename }",
    ] {
        check(query, None).unwrap();
    }
    let query = "query Normal { __typename } query Discovery { __schema { types { name } } }";
    check(query, Some("Normal")).unwrap();
    assert!(matches!(
        check(query, Some("Discovery")),
        Err(Error::IntrospectionDisabled)
    ));
    assert!(matches!(
        check(query, None),
        Err(Error::AnonymousOperationNotFound)
    ));
    assert!(matches!(
        check(query, Some("Missing")),
        Err(Error::OperationNotFound { .. })
    ));
}

#[test]
fn introspection_policy_uses_normal_document_validation() {
    assert!(matches!(
        check("query A { __typename } query A { __typename }", Some("A")),
        Err(Error::DuplicateOperationDefinitions { .. })
    ));
    assert!(matches!(
        check("{ ... A } fragment A on Query { ... A }", None),
        Err(Error::CycleDetected(_))
    ));
    assert!(matches!(
        check(
            "{ ... A } fragment A on Query { __typename } fragment A on Query { __schema { types { name } } }",
            None
        ),
        Err(Error::DuplicateFragmentDefinitions { .. })
    ));
    assert!(matches!(
        check("{ ... Missing }", None),
        Err(Error::UnknownFragment(_))
    ));
}
