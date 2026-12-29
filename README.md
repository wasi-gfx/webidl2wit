# `webidl2wit` - WebIDL to wit converter

> [!WARNING]
> This project is a Work In Progress ("WIP")

This project converts [WebIDL][webidl] to [WebAssembly Interface Types ("WIT")][wit], enabling WebAssembly components
to interact with interfaces (most importantly browser primitives) defined via WebIDL.

[webidl]: https://developer.mozilla.org/en-US/docs/Glossary/WebIDL
[wit]: https://github.com/WebAssembly/component-model/blob/main/design/mvp/WIT.md

## Usage

`webidl2wit` can be used as a library from your project:

```toml
webidl2wit = "0.1.0"
```

`webidl2wit` can also be used as a CLI, via the workspace [member project `webidl2wit-cli`](./crates/webidl2wit-cli`):

```console
cargo install webidl2wit-cli
```

## Type conversions

This section lists the type conversions between WebIDL and WIT, as implemented by `webidl2wit`:

| WebIDL type                     | wit type                  |
|:--------------------------------|:--------------------------|
| `any`                           | ❓                        |
| `undefined`                     | just leave it out         |
| `boolean`                       | `bool`                    |
| `byte`                          | `s8`                      |
| `octet`                         | `u8`                      |
| `short`                         | `s16`                     |
| `unsigned short`                | `u16`                     |
| `long`                          | `s32`                     |
| `unsigned long`                 | `u32`                     |
| `long long`                     | `s64`                     |
| `unsigned long long`            | `u64`                     |
| `float`                         | `f32`                     |
| `unrestricted float`            | `f32`                     |
| `double`                        | `f64`                     |
| `unrestricted double`           | `f64`                     |
| `bigint`                        | ❓                        |
| `DOMString`                     | `string`                  |
| `ByteString`                    | `string`                  |
| `USVString`                     | `string`                  |
| `object`                        | ❓                        |
| `symbol`                        | ❓                        |
| `interface`                     | `resource` or `interface` |
| `callback interface`            | ❓                        |
| `dictionary`                    | `record`                  |
| `enum`                          | `enum`                    |
| `callback`                      | `func`                    |
| `constructor`                   | `constructor`             |
| `T?` (optional)                 | `option<T>`               |
| `sequence<T>`                   | `list<T>`                 |
| `record<K, V>`                  | A custom resource         |
| `Promise<T>`                    | `future<T>`               |
| `or` (union)                    | `variant`                 |
| Buffer types (e.g. `Int8Array`) | A custom resource         |
| `FrozenArray<T>`                | `list<T>`                 |
| `ObservableArray<T>`            | ❓                        |
| `readonly setlike<T>`           | Adds `has` and `values`   |
| `setlike<T>`                    | Not supported yet         |
| `iterable<T>`                   | Adds `values`             |
| `iterable<K, V>`                | Adds `keys`, `values` and `entries` |
| `maplike<K, V>`                 | Not supported yet         |
| `namespace`                     | `resource` or `interface` |
| `typedef`                       | `type`                    |
| `const`                         | A getter                  |
| `EventHandler`                  | `stream`                  |

❓ = Not yet sure how to deal with this type.

### Typed promise rejections (library)

WebIDL's `Promise<T>` has no rejection type. To expose one explicitly, declare
an enum in the input and select operations by their generated WIT names:

```rust
use webidl2wit::{webidl_to_wit_with_errors, ErrorMapping};

let policy = [ErrorMapping::Promise {
    resource: Some("directory"),
    operation: "remove-entry",
    error: "access-error",
}];
let package = webidl_to_wit_with_errors(definitions, options, &policy)?;
```

This changes `Promise<undefined>` to an async function returning
`result<_, access-error>`; a value becomes `result<T, access-error>`.
Use `resource: None` for singleton functions. Select a method on its declaring
resource, not on each derived resource. Missing, duplicate, or non-async
targets and unknown error enums are conversion errors even in skip mode.
The host supplies the exception-to-case mapping. Promise-valued attributes,
unselected operations, `webidl_to_wit`, and the CLI keep their existing ABI.

### Fallible resource constructors

`ErrorMapping::Constructor { resource: "audio-context", error: "audio-error" }`
opts into `constructor() -> result<audio-context, audio-error>`. This requires
a WIT consumer supporting fallible constructors. Success returns the newly
owned resource; failure returns only the named enum. Construction remains
synchronous. The policy does not infer failures from WebIDL attributes, add
a second factory call, or apply a parent's constructor to derived types.
