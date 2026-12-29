use similar_asserts::assert_eq;
use std::{fs, path::Path};
use webidl2wit::{ConversionOptions, ErrorMapping, HandleUnsupported, ResourceInheritance};

fn assert_wit_parses(path: &str) {
    let mut resolve = wit_parser::Resolve::new();
    resolve
        .push_file(format!("./tests/inputs/{path}.wit"))
        .unwrap();
}

fn compare(path: &str, opts: ConversionOptions) {
    assert_wit_parses(path);
    let webidl_input =
        fs::read_to_string(Path::new(&format!("./tests/inputs/{path}.idl"))).unwrap();
    let wit_input = fs::read_to_string(Path::new(&format!("./tests/inputs/{path}.wit"))).unwrap();

    let webidl_ast = weedle::parse(&webidl_input).unwrap();
    let wit_ast = webidl2wit::webidl_to_wit(webidl_ast, opts).unwrap();
    let wit_output = wit_ast.to_string();

    assert_eq!(wit_input, wit_output)
}

#[test]
fn enum_() {
    compare("enum", Default::default());
}

#[test]
fn inheritance() {
    compare(
        "inheritance",
        ConversionOptions {
            resource_inheritance: ResourceInheritance::Both,
            ..Default::default()
        },
    );
}

#[test]
fn option() {
    compare("option", Default::default());
}

#[test]
fn order() {
    compare(
        "order",
        ConversionOptions {
            resource_inheritance: ResourceInheritance::DuplicateMethods,
            ..Default::default()
        },
    );
}

#[test]
fn resource() {
    compare("resource", Default::default());
}

#[test]
fn record() {
    compare("record", Default::default());
}

#[test]
fn empty_dictionary() {
    compare("empty-dictionary", Default::default());
}

#[test]
fn type_() {
    compare("type", Default::default());
}

#[test]
fn borrow_params() {
    compare("borrow-params", Default::default());
}

#[test]
fn webgpu() {
    compare(
        "webgpu",
        ConversionOptions {
            phantom_interface: vec![
                "Navigator".into(),
                "WorkerNavigator".into(),
                "HTMLVideoElement".into(),
                "HTMLImageElement".into(),
                "VideoFrame".into(),
                "ImageBitmap".into(),
                "ImageData".into(),
                "EventTarget".into(),
                "DOMException".into(),
                "Event".into(),
            ],
            phantom_dictionaries: vec![
                "EventInit".into(),
                "PredefinedColorSpace".into(),
                "HTMLCanvasElement".into(),
                "OffscreenCanvas".into(),
            ],
            resource_inheritance: ResourceInheritance::DuplicateMethods,
            ..Default::default()
        },
    );
}

#[test]
fn iterable() {
    compare("iterable", Default::default());
}

#[test]
fn iterable_singleton() {
    compare(
        "iterable-singleton",
        ConversionOptions {
            singleton_interface: Some("Collection".into()),
            ..Default::default()
        },
    );
}

#[test]
fn setlike_singleton() {
    compare(
        "setlike-singleton",
        ConversionOptions {
            singleton_interface: Some("Collection".into()),
            ..Default::default()
        },
    );
}

#[test]
fn console() {
    compare(
        "console",
        ConversionOptions {
            singleton_interface: Some("console".into()),
            ..Default::default()
        },
    );
}

#[test]
fn overloading() {
    compare(
        "overloading",
        ConversionOptions {
            singleton_interface: Some("overloading".into()),
            unsupported_features: HandleUnsupported::Warn,
            ..Default::default()
        },
    );
}

#[test]
fn window() {
    compare(
        "window",
        ConversionOptions {
            phantom_interface: vec!["EventTarget".into()],
            phantom_dictionaries: vec!["StructuredSerializeOptions".into()],
            ..Default::default()
        },
    );
}

#[test]
fn custom_resources() {
    compare("custom-resources", Default::default());
}

#[test]
fn unsupported() {
    compare(
        "unsupported",
        ConversionOptions {
            unsupported_features: HandleUnsupported::Warn,
            singleton_interface: Some("Singleton".into()),
            ..Default::default()
        },
    );
}

#[test]
fn html_element() {
    compare(
        "html-element",
        ConversionOptions {
            unsupported_features: HandleUnsupported::Warn,
            ..Default::default()
        },
    );
}

#[test]
fn unknown_parent() {
    compare(
        "unknown-parent",
        ConversionOptions {
            unsupported_features: HandleUnsupported::Warn,
            resource_inheritance: ResourceInheritance::Both,
            ..Default::default()
        },
    );
}

#[test]
fn unknown_parent_is_an_error_when_bailing() {
    let webidl_input = fs::read_to_string("./tests/inputs/unknown-parent.idl").unwrap();
    let webidl_ast = weedle::parse(&webidl_input).unwrap();
    let result = webidl2wit::webidl_to_wit(webidl_ast, Default::default());
    assert!(result.is_err());
}

#[test]
fn promise_errors() {
    use ErrorMapping::Promise;
    let input = fs::read_to_string("./tests/inputs/promise-errors.idl").unwrap();
    let ast = weedle::parse(&input).unwrap();
    let opts = ConversionOptions {
        singleton_interface: Some("Picker".into()),
        resource_inheritance: ResourceInheritance::DuplicateMethods,
        ..Default::default()
    };
    let mappings = [
        Promise {
            resource: Some("directory"),
            operation: "resolve",
            error: "access-error",
        },
        Promise {
            resource: Some("directory"),
            operation: "remove-entry",
            error: "access-error",
        },
        Promise {
            resource: Some("speech-recognition"),
            operation: "install",
            error: "access-error",
        },
        Promise {
            resource: None,
            operation: "open-files",
            error: "picker-error",
        },
    ];
    let wit = webidl2wit::webidl_to_wit_with_errors(ast, opts, &mappings).unwrap();
    assert_wit_parses("promise-errors");
    assert_eq!(
        fs::read_to_string("./tests/inputs/promise-errors.wit").unwrap(),
        wit.to_string()
    );
}

#[test]
fn rejects_stale_or_invalid_promise_mappings() {
    let input = fs::read_to_string("./tests/inputs/promise-errors.idl").unwrap();
    let rule = |operation, error| ErrorMapping::Promise {
        resource: Some("directory"),
        operation,
        error,
    };
    let valid = rule("resolve", "access-error");
    for mappings in [
        vec![rule("close", "access-error")],
        vec![rule("missing", "access-error")],
        vec![rule("resolve", "entry")],
        vec![valid, valid],
    ] {
        let ast = weedle::parse(&input).unwrap();
        assert!(webidl2wit::webidl_to_wit_with_errors(ast, Default::default(), &mappings).is_err());
    }
}

#[test]
fn constructor_errors() {
    let input = fs::read_to_string("./tests/inputs/constructor-errors.idl").unwrap();
    let ast = weedle::parse(&input).unwrap();
    let opts = ConversionOptions {
        resource_inheritance: ResourceInheritance::DuplicateMethods,
        ..Default::default()
    };
    let mappings = [
        ErrorMapping::Constructor {
            resource: "audio-context",
            error: "audio-error",
        },
        ErrorMapping::Constructor {
            resource: "audio-worklet-node",
            error: "audio-error",
        },
        ErrorMapping::Promise {
            resource: Some("audio-context"),
            operation: "resume",
            error: "audio-error",
        },
    ];
    let wit = webidl2wit::webidl_to_wit_with_errors(ast, opts, &mappings).unwrap();
    assert_wit_parses("constructor-errors");
    assert_eq!(
        fs::read_to_string("./tests/inputs/constructor-errors.wit").unwrap(),
        wit.to_string()
    );
}

#[test]
fn rejects_missing_and_duplicate_constructors() {
    let input = fs::read_to_string("./tests/inputs/constructor-errors.idl").unwrap();
    let rule = |resource| ErrorMapping::Constructor {
        resource,
        error: "audio-error",
    };
    for mappings in [
        vec![rule("offline-node")],
        vec![rule("audio-context"), rule("audio-context")],
    ] {
        let ast = weedle::parse(&input).unwrap();
        assert!(webidl2wit::webidl_to_wit_with_errors(ast, Default::default(), &mappings).is_err());
    }
}
