use similar_asserts::assert_eq;
use std::{fs, path::Path};
use webidl2wit::{ConversionOptions, HandleUnsupported, ResourceInheritance};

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

// Parse errors and panics must not pass as expected conversion errors.
fn compare_error(path: &str, opts: ConversionOptions) {
    let source = fs::read_to_string(format!("./tests/inputs/{path}.idl")).unwrap();
    let expected = fs::read_to_string(format!("./tests/inputs/{path}.err")).unwrap();
    let ast = weedle::parse(&source).unwrap();
    let err = webidl2wit::webidl_to_wit(ast, opts).unwrap_err();
    assert_eq!(expected.trim_end(), err.to_string());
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
    compare_error("unknown-parent", Default::default());
}

#[test]
fn missing_dictionary_parent() {
    compare_error("missing-dictionary-parent", Default::default());
}

#[test]
fn singleton_constructor() {
    compare_error(
        "singleton-constructor",
        ConversionOptions {
            singleton_interface: Some("Receiver".into()),
            ..Default::default()
        },
    );
}
