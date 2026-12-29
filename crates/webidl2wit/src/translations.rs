use std::collections::{BTreeMap, HashMap, HashSet};
use std::fmt;

use anyhow::{bail, Context};
use hashlink::LinkedHashMap;
use heck::{ToKebabCase, ToPascalCase};
use itertools::Itertools;
use weedle::{Definition, Definitions as WebIdlDefinitions};
use wit_encoder::{Field, Ident, Interface, InterfaceItem, ResourceFunc, StandaloneFunc, World};

use crate::borrow_params::params_resources_borrow;

/// conversion options.
#[derive(Clone, Debug)]
pub struct ConversionOptions {
    /// Name of package for generated wit.
    ///
    /// When using the outputted wit in a JS environment, it is recommended to use the "webidl:"
    /// namespace.
    ///
    /// This lets tools like Jco know that this wit represents bindings to built in functions.
    ///
    /// Example
    /// ```
    /// # use webidl2wit::PackageName;
    /// PackageName::new("webidl", "my-package", None);
    /// ```
    ///
    pub package_name: crate::PackageName,
    /// Interface to hold the generated types and functions.
    pub interface_name: String,
    /// When set, treats the given interface name as a singleton, flattening
    /// its functions as top-level interface functions of an interface of the given name.
    ///
    /// When using the outputted wit in a JS environment, it is recommended to make this name
    /// match the global name of the interface, with a `global-` prefix, for transparent runtime
    /// support in Jco.
    ///
    /// For example in Jco, `globalThis.console` or `globalThis.navigator.gpu` can be reflected as
    /// global-console or global-navigator-gpu respectively to automatically bind these globals.
    pub singleton_interface: Option<String>,
    /// Skip unsupported features.
    pub unsupported_features: HandleUnsupported,
    /// Items - usually global singletons - that if encountered should get a get-[self] func, and get a dedicated world.
    pub global_singletons: HashSet<String>,
    /// Add empty interfaces with these names.
    /// Useful if the WebIDL references interfaces not defined in the input.
    pub phantom_interface: Vec<String>,
    /// Add empty dictionary with these names.
    /// Useful if the WebIDL references dictionaries not defined in the input.
    pub phantom_dictionaries: Vec<String>,
    /// How to handle resource inheritance.
    pub resource_inheritance: ResourceInheritance,
}

#[derive(Clone, Debug, Default)]
pub enum HandleUnsupported {
    /// Bail on unsupported features (default)
    #[default]
    Bail,
    /// Skip unsupported features
    Skip,
    /// Skip and warn unsupported features
    Warn,
}

#[derive(Clone, Debug, Default)]
pub enum ResourceInheritance {
    /// Add an `as-[base]` method to the resource, and add an as-[child] method to the base.
    #[default]
    AsMethods,
    /// Duplicate all the method from the base on the resource.
    DuplicateMethods,
    /// Combine solutions from `AsMethods` and `DuplicateMethods`.
    Both,
}

impl Default for ConversionOptions {
    fn default() -> Self {
        Self {
            package_name: wit_encoder::PackageName::new("webidl", "my-package-idl", None),
            interface_name: "my-interface".into(),
            unsupported_features: HandleUnsupported::default(),
            global_singletons: [
                "Window",
                "WorkerGlobalScope",
                "SharedWorkerGlobalScope",
                "ServiceWorkerGlobalScope",
                "DedicatedWorkerGlobalScope",
            ]
            .into_iter()
            .map(|x| x.into())
            .collect(),
            singleton_interface: None,
            phantom_interface: Vec::new(),
            phantom_dictionaries: Vec::new(),
            resource_inheritance: ResourceInheritance::default(),
        }
    }
}

pub(super) struct State<'a> {
    pub unsupported_features: HandleUnsupported,
    pub interface: wit_encoder::Interface,
    pub mixins: HashMap<String, Vec<weedle::interface::InterfaceMember<'a>>>,
    // Resource names do know what needs to be borrowed.
    // Add these methods to the resource once they're found.
    // Used when partial interface is found before the main, or include is found before main declaration.
    pub waiting_resource_methods: HashMap<Ident, Vec<wit_encoder::ResourceFunc>>,
    // Mixin includes that were found before the mixin declaration.
    pub waiting_includes: HashMap<String, Vec<Ident>>,
    // TODO: don't treat any as special. Have a set for defined types instead.
    pub any_found: bool,
    skipped_definitions: HashSet<&'a str>,
    pub resource_inheritance: ResourceInheritance,
    // Using BTreeMap for to keep sorting. Otherwise, parent's `as-child` methods don't keep their order
    resource_inheritance_map: BTreeMap<Ident, Ident>,
    record_inheritance_map: BTreeMap<Ident, Ident>,
}

fn handle_unsupported(
    name: impl fmt::Display,
    feature: &str,
    handle_unsupported: &HandleUnsupported,
) {
    match handle_unsupported {
        HandleUnsupported::Bail => {
            todo!("WebIDL feature [{feature}] for item [{name}] is unsupported")
        }
        HandleUnsupported::Skip => {}
        HandleUnsupported::Warn => {
            eprintln!("WARN: Skipping {} as {} is unsupported", name, feature);
        }
    }
}

const EMPTY_RECORD_FIELD_NAME: &str = "placeholder";
const EMPTY_RECORD_DOCS: &str = "Dictionary without members, so a placeholder field is added.";
const EMPTY_RECORD_UNKNOWN_PARENT_DOCS: &str = "Dictionary whose members come from a parent that is not defined, so a placeholder field is added.";
const EMPTY_RECORD_SPEC: &str = "> Empty types, such as records with no fields, are not permitted, to avoid complications in source languages.\nhttps://github.com/WebAssembly/component-model/blob/main/design/mvp/CanonicalABI.md#element-size";

/// A parent named in an inheritance clause has no definition in the input.
fn unknown_parent(
    child: &Ident,
    parent: &Ident,
    handle_unsupported: &HandleUnsupported,
) -> anyhow::Result<()> {
    match handle_unsupported {
        HandleUnsupported::Bail => bail!("Parent {parent} of {child} not found"),
        HandleUnsupported::Skip => Ok(()),
        HandleUnsupported::Warn => {
            eprintln!("WARN: Skipping unknown parent {parent} of {child}");
            Ok(())
        }
    }
}

pub fn webidl_to_wit(
    mut webidl: WebIdlDefinitions,
    options: ConversionOptions,
) -> anyhow::Result<wit_encoder::Package> {
    let mut prepent = Vec::new();
    prepent.extend(options.phantom_interface.into_iter().map(|name| {
        // TODO: find a better way around lifetimes than leaking.
        let name = Box::leak(Box::new(name));
        Definition::Interface(weedle::InterfaceDefinition {
            attributes: None,
            interface: weedle::term::Interface,
            identifier: weedle::common::Identifier(name),
            inheritance: None,
            members: Default::default(),
            semi_colon: weedle::term::SemiColon,
        })
    }));
    prepent.extend(options.phantom_dictionaries.into_iter().map(|name| {
        // TODO: find a better way around lifetimes than leaking.
        let name = Box::leak(Box::new(name));
        Definition::Dictionary(weedle::DictionaryDefinition {
            attributes: None,
            dictionary: weedle::term::Dictionary,
            identifier: weedle::common::Identifier(name),
            inheritance: None,
            members: Default::default(),
            semi_colon: weedle::term::SemiColon,
        })
    }));
    webidl.splice(0..0, prepent);

    let mut package = wit_encoder::Package::new(options.package_name);

    // We generate a world or every global singleton.
    // These include Window, WorkerGlobalScope, SharedWorkerGlobalScope, ServiceWorkerGlobalScope,
    // DedicatedWorkerGlobalScope, whenever they are defined.
    let global_world_singletons = webidl
        .iter()
        .filter_map(|item| match item {
            Definition::Interface(wi_interface) => {
                if options
                    .global_singletons
                    .contains(wi_interface.identifier.0)
                {
                    Some(ident_name(wi_interface.identifier.0))
                } else {
                    None
                }
            }
            _ => None,
        })
        .collect::<Vec<Ident>>();

    let mut state = State {
        unsupported_features: options.unsupported_features,
        interface: Interface::new(options.interface_name.clone()),
        mixins: HashMap::new(),
        waiting_resource_methods: HashMap::new(),
        waiting_includes: HashMap::new(),
        any_found: false,
        skipped_definitions: crate::skipped_callbacks::skipped_definitions(&webidl),
        resource_inheritance: options.resource_inheritance,
        resource_inheritance_map: BTreeMap::new(),
        record_inheritance_map: BTreeMap::new(),
    };

    let resource_names: HashSet<Ident> = webidl
        .iter()
        .filter_map(|item| match item {
            Definition::Interface(wi_interface) => {
                if options
                    .singleton_interface
                    .as_ref()
                    .map(|singleton_iface| singleton_iface == wi_interface.identifier.0)
                    .unwrap_or(false)
                {
                    None
                } else {
                    Some(ident_name(wi_interface.identifier.0))
                }
            }
            _ => None,
        })
        .collect();

    for item in webidl {
        match item {
            Definition::Callback(c) => {
                handle_unsupported(c.identifier.0, "callback", &state.unsupported_features);
                continue;
            }
            Definition::CallbackInterface(c) => {
                handle_unsupported(
                    c.identifier.0,
                    "callback interface",
                    &state.unsupported_features,
                );
                continue;
            }
            Definition::InterfaceMixin(mixin) => {
                let mixin_name = mixin.identifier.0.to_string();
                let members = mixin
                    .members
                    .body
                    .into_iter()
                    .map(|member| mixin_to_interface_member(member))
                    .collect_vec();
                state.mixins.insert(mixin_name.clone(), members.clone());
                if let Some(resources) = state.waiting_includes.remove(&mixin_name) {
                    for resource in resources {
                        state.interface_members_to_functions(&resource, &members.clone(), false)?;
                    }
                }
            }
            Definition::Namespace(namespace) => {
                let members = namespace
                    .members
                    .body
                    .into_iter()
                    .map(|member| namespace_to_interface_member(member))
                    .collect_vec();
                let is_singleton = options
                    .singleton_interface
                    .as_ref()
                    .map(|singleton_iface| singleton_iface == namespace.identifier.0)
                    .unwrap_or(false);
                let interface_name = ident_name(namespace.identifier.0);
                if !is_singleton {
                    let resource = wit_encoder::Resource::empty();
                    let type_def = wit_encoder::TypeDef::new(
                        interface_name.clone(),
                        wit_encoder::TypeDefKind::Resource(resource),
                    );
                    state.interface.type_def(type_def);
                }
                state.interface_members_to_functions(&interface_name, &members, is_singleton)?;
            }
            Definition::PartialInterface(wi_interface) => {
                let resource_name = ident_name(wi_interface.identifier.0);
                state.interface_members_to_functions(
                    &resource_name,
                    &wi_interface.members.body,
                    false,
                )?;
            }
            Definition::PartialInterfaceMixin(m) => {
                handle_unsupported(
                    m.identifier.0,
                    "partial interface mixin",
                    &state.unsupported_features,
                );
                continue;
            }
            Definition::PartialDictionary(d) => {
                handle_unsupported(
                    d.identifier.0,
                    "partial dictionary",
                    &state.unsupported_features,
                );
                continue;
            }
            Definition::PartialNamespace(n) => {
                handle_unsupported(
                    n.identifier.0,
                    "partial namespace",
                    &state.unsupported_features,
                );
                continue;
            }
            Definition::IncludesStatement(mixin) => {
                let mixin_name = mixin.rhs_identifier.0.to_string();
                let resource_name = ident_name(mixin.lhs_identifier.0);
                let mixin = state.mixins.get(&mixin_name).cloned();
                match mixin {
                    Some(mixin) => {
                        state.interface_members_to_functions(&resource_name, &mixin, false)?;
                    }
                    None => match state.waiting_includes.get_mut(&mixin_name) {
                        Some(v) => {
                            v.push(resource_name);
                        }
                        None => {
                            state
                                .waiting_includes
                                .insert(mixin_name, vec![resource_name]);
                        }
                    },
                }
            }
            Definition::Implements(i) => {
                handle_unsupported(
                    i.lhs_identifier.0,
                    "implements",
                    &state.unsupported_features,
                );
                continue;
            }
            Definition::Typedef(wi_type) => {
                if state.skipped_definitions.contains(wi_type.identifier.0) {
                    handle_unsupported(
                        wi_type.identifier.0,
                        "typedef of a skipped type",
                        &state.unsupported_features,
                    );
                    continue;
                }
                let type_ = state.wi2w_type(&wi_type.type_.type_, false)?;
                let type_def = wit_encoder::TypeDef::type_(ident_name(wi_type.identifier.0), type_);
                state.interface.type_def(type_def);
            }
            Definition::Interface(wi_interface) => {
                let is_singleton = options
                    .singleton_interface
                    .as_ref()
                    .map(|singleton_iface| singleton_iface == wi_interface.identifier.0)
                    .unwrap_or(false);
                let interface_name = ident_name(wi_interface.identifier.0);
                if is_singleton {
                    if let Some(_inheritance) = wi_interface.inheritance {
                        handle_unsupported(
                            wi_interface.identifier.0,
                            "singleton inheritance",
                            &state.unsupported_features,
                        );
                    }
                } else {
                    let resource = wit_encoder::Resource::empty();
                    if let Some(inheritance) = wi_interface.inheritance {
                        let base_name = ident_name(inheritance.identifier.0);
                        state
                            .resource_inheritance_map
                            .insert(interface_name.clone(), base_name);
                    }
                    let type_def = wit_encoder::TypeDef::new(
                        interface_name.clone(),
                        wit_encoder::TypeDefKind::Resource(resource),
                    );
                    state.interface.type_def(type_def);
                }
                state.interface_members_to_functions(
                    &interface_name,
                    &wi_interface.members.body,
                    is_singleton,
                )?;
            }
            Definition::Dictionary(dict) => {
                let fields = dict
                    .members
                    .body
                    .iter()
                    .filter_map(|mem| {
                        if state.references_skipped(&mem.type_) {
                            handle_unsupported(
                                format!("{}.{}", dict.identifier.0, mem.identifier.0),
                                "dictionary member of a skipped type",
                                &state.unsupported_features,
                            );
                            return None;
                        }
                        let name = ident_name(mem.identifier.0);
                        let ty = state.wi2w_type(&mem.type_, mem.required.is_none()).unwrap();
                        Some((name, ty).into())
                    })
                    .collect::<Vec<Field>>();

                let record_name = ident_name(dict.identifier.0);

                if let Some(inheritance) = dict.inheritance {
                    let base_name = ident_name(inheritance.identifier.0);
                    state
                        .record_inheritance_map
                        .insert(record_name.clone(), base_name);
                }

                let type_def = wit_encoder::TypeDef::record(record_name, fields);
                state.interface.type_def(type_def);
            }
            Definition::Enum(e) => {
                let cases = e.values.body.list.iter().map(|case| {
                    let name = if case.0.is_empty() { "default" } else { case.0 };
                    wit_encoder::EnumCase::new(ident_name(name))
                });
                let type_def = wit_encoder::TypeDef::enum_(ident_name(e.identifier.0), cases);
                state.interface.type_def(type_def);
            }
        }
    }

    state.handle_resource_inheritance()?;
    let records_missing_parent = state.handle_record_inheritance()?;
    state.fill_empty_records(&records_missing_parent);

    params_resources_borrow(&mut state.interface, &resource_names);

    for global_name in global_world_singletons {
        let mut func = StandaloneFunc::new(format!("get-{}", global_name.clone()), false);
        func.set_result(Some(wit_encoder::Type::named(global_name.clone())));
        state.interface.function(func);
        let mut world = World::new(global_name.clone());
        world.named_interface_import(options.interface_name.clone());
        package.world(world);
    }

    package.interface(state.interface);

    Ok(package)
}

impl State<'_> {
    fn references_skipped(&self, ty: &weedle::types::Type) -> bool {
        crate::skipped_callbacks::references_skipped(ty, &self.skipped_definitions)
    }

    fn supported_args<'a, 'idl>(
        &self,
        interface: &Ident,
        name: &str,
        args: &'a weedle::argument::ArgumentList<'idl>,
    ) -> Option<&'a [weedle::argument::Argument<'idl>]> {
        use weedle::argument::Argument;
        let mut args = args.list.as_slice();
        // Keep the promise form of e.g. decodeAudioData. Only a trailing run of
        // optional arguments can be omitted without shifting other positions.
        while let Some(Argument::Single(arg)) = args.last() {
            if arg.optional.is_none() || !self.references_skipped(&arg.type_.type_) {
                break;
            }
            handle_unsupported(
                format!("{interface}.{name} argument {}", arg.identifier.0),
                "optional argument using a skipped type",
                &self.unsupported_features,
            );
            args = &args[..args.len() - 1];
        }
        if args.iter().any(|arg| match arg {
            Argument::Single(a) => self.references_skipped(&a.type_.type_),
            Argument::Variadic(a) => self.references_skipped(&a.type_),
        }) {
            handle_unsupported(
                format!("{interface}.{name}"),
                "argument using a skipped type",
                &self.unsupported_features,
            );
            return None;
        }
        Some(args)
    }

    fn function_args(
        &mut self,
        args: &[weedle::argument::Argument],
    ) -> anyhow::Result<wit_encoder::Params> {
        Ok(args
            .iter()
            .map(|arg| match arg {
                weedle::argument::Argument::Variadic(varg) => {
                    let name = ident_name(varg.identifier.0);
                    let type_ = self.wi2w_type(&varg.type_, false).unwrap();
                    let type_ = wit_encoder::Type::List(Box::new(type_));
                    (name, type_)
                }
                weedle::argument::Argument::Single(arg) => {
                    let name = ident_name(arg.identifier.0);
                    let optional = arg.optional.is_some();
                    let type_ = self.wi2w_type(&arg.type_.type_, optional).unwrap();
                    (name, type_)
                }
            })
            .collect())
    }

    fn interface_members_to_functions<'b>(
        &mut self,
        interface_name: &'b wit_encoder::Ident,
        members: impl IntoIterator<Item = &'b weedle::interface::InterfaceMember<'b>>,
        singleton_interface: bool,
    ) -> anyhow::Result<()> {
        enum Funcs {
            Standalone(LinkedHashMap<Ident, Vec<wit_encoder::StandaloneFunc>>),
            Resource(LinkedHashMap<Ident, Vec<wit_encoder::ResourceFunc>>),
        }
        let mut functions = match singleton_interface {
            true => Funcs::Standalone(LinkedHashMap::new()),
            false => Funcs::Resource(LinkedHashMap::new()),
        };
        for member in members {
            use weedle::interface::{InterfaceMember, IterableInterfaceMember};
            let skipped_item = match member {
                InterfaceMember::Setlike(set) => self.references_skipped(&set.generics.body.type_),
                InterfaceMember::Iterable(IterableInterfaceMember::Single(it)) => {
                    self.references_skipped(&it.generics.body.type_)
                }
                InterfaceMember::Iterable(IterableInterfaceMember::Double(it)) => {
                    self.references_skipped(&it.generics.body.0.type_)
                        || self.references_skipped(&it.generics.body.2.type_)
                }
                _ => false,
            };
            if skipped_item {
                handle_unsupported(
                    interface_name,
                    "collection using a skipped type",
                    &self.unsupported_features,
                );
                continue;
            }
            match member {
                weedle::interface::InterfaceMember::Const(const_) => {
                    fn const_type_to_wi_type(
                        const_type: weedle::types::ConstType,
                    ) -> weedle::types::Type {
                        use weedle::types::{ConstType, SingleType, Type};
                        match const_type {
                            ConstType::Integer(t) => Type::Single(SingleType::NonAny(t.into())),
                            ConstType::FloatingPoint(t) => {
                                Type::Single(SingleType::NonAny(t.into()))
                            }
                            ConstType::Boolean(t) => Type::Single(SingleType::NonAny(t.into())),
                            ConstType::Byte(t) => Type::Single(SingleType::NonAny(t.into())),
                            ConstType::Octet(t) => Type::Single(SingleType::NonAny(t.into())),
                            ConstType::Identifier(t) => Type::Single(SingleType::NonAny(t.into())),
                        }
                    }

                    let const_name = ident_name(const_.identifier.0).to_string().to_uppercase();
                    let wit_type = const_type_to_wi_type(const_.const_type.clone());
                    let type_ = self.wi2w_type(&wit_type, false)?;

                    match &mut functions {
                        Funcs::Standalone(functions) => {
                            let mut function =
                                wit_encoder::StandaloneFunc::new(const_name.clone(), false);
                            function.set_result(Some(type_));
                            functions.insert(const_name.into(), vec![function]);
                        }
                        Funcs::Resource(functions) => {
                            let mut function =
                                wit_encoder::ResourceFunc::static_(const_name.clone(), false);
                            function.set_result(Some(type_));
                            functions.insert(const_name.into(), vec![function]);
                        }
                    }
                }
                weedle::interface::InterfaceMember::Iterable(iterable) => {
                    // Each accessor returns a snapshot of the collection:
                    // `iterable<V>` -> `values: func() -> list<V>`,
                    // `iterable<K, V>` -> `keys: func() -> list<K>`, `values: func() -> list<V>`,
                    // and `entries: func() -> list<tuple<K, V>>`.
                    let accessors = match iterable {
                        weedle::interface::IterableInterfaceMember::Single(single) => {
                            let value = self.wi2w_type(&single.generics.body.type_, false)?;
                            vec![("values", value)]
                        }
                        weedle::interface::IterableInterfaceMember::Double(double) => {
                            let key = self.wi2w_type(&double.generics.body.0.type_, false)?;
                            let value = self.wi2w_type(&double.generics.body.2.type_, false)?;
                            vec![
                                ("keys", key.clone()),
                                ("values", value.clone()),
                                ("entries", wit_encoder::Type::tuple([key, value])),
                            ]
                        }
                    };
                    for (name, item_type) in accessors {
                        let name = Ident::new(name);
                        let list = wit_encoder::Type::list(item_type);
                        match &mut functions {
                            Funcs::Standalone(functions) => {
                                let mut function =
                                    wit_encoder::StandaloneFunc::new(name.clone(), false);
                                function.set_result(Some(list));
                                functions.insert(name, vec![function]);
                            }
                            Funcs::Resource(functions) => {
                                let mut function =
                                    wit_encoder::ResourceFunc::method(name.clone(), false);
                                function.set_result(Some(list));
                                functions.insert(name, vec![function]);
                            }
                        }
                    }
                }
                weedle::interface::InterfaceMember::AsyncIterable(_) => {
                    handle_unsupported(
                        interface_name,
                        "async iterable",
                        &self.unsupported_features,
                    );
                    continue;
                }
                weedle::interface::InterfaceMember::Maplike(_) => {
                    handle_unsupported(interface_name, "maplike", &self.unsupported_features);
                    continue;
                }
                weedle::interface::InterfaceMember::Setlike(setlike) => match &mut functions {
                    Funcs::Standalone(functions) => {
                        let set_methods = self.interface_set_methods(setlike)?;
                        for (name, func) in set_methods {
                            functions.insert(name, vec![func]);
                        }
                    }
                    Funcs::Resource(functions) => {
                        let set_methods = self.resource_set_methods(setlike)?;
                        for (name, func) in set_methods {
                            functions.insert(name, vec![func]);
                        }
                    }
                },
                weedle::interface::InterfaceMember::Stringifier(_) => {
                    handle_unsupported(interface_name, "stringifier", &self.unsupported_features);
                    continue;
                }
                weedle::interface::InterfaceMember::Attribute(attr) => {
                    // EventHandler attributes lower to streams, even when the input
                    // includes HTML's typedef of a callback.
                    let event_handler = matches!(&attr.type_.type_,
                        weedle::types::Type::Single(weedle::types::SingleType::NonAny(
                            weedle::types::NonAnyType::Identifier(id)
                        )) if id.type_.0 == "EventHandler" && id.q_mark.is_none() && attr.identifier.0.starts_with("on")
                    );
                    if !event_handler && self.references_skipped(&attr.type_.type_) {
                        handle_unsupported(
                            format!("{}.{}", interface_name, attr.identifier.0),
                            "attribute of a skipped type",
                            &self.unsupported_features,
                        );
                        continue;
                    }
                    let attr_name = ident_name(attr.identifier.0);
                    let mut attr_type = self.wi2w_type(&attr.type_.type_, false)?;
                    let mut setter_name = attr
                        .readonly
                        .is_none()
                        .then(|| ident_name(&format!("set-{}", attr_name.raw_name())));
                    let is_static = matches!(
                        attr.modifier,
                        Some(weedle::interface::StringifierOrInheritOrStatic::Static(_))
                    );

                    if matches!(&attr_type, wit_encoder::Type::Named(name) if name.raw_name() == "event-handler")
                    {
                        if !attr_name.raw_name().starts_with("on") {
                            panic!("EventHandler without `on` prefix");
                        }
                        // TODO: how can we get the event type here
                        attr_type = wit_encoder::Type::Stream(None);
                        setter_name = None;
                    }

                    match &mut functions {
                        Funcs::Standalone(functions) => {
                            if is_static {
                                bail!(
                                    "Static functions unsupported for singleton interface {}",
                                    interface_name
                                );
                            }
                            let mut getter =
                                wit_encoder::StandaloneFunc::new(attr_name.clone(), false);
                            getter.set_result(Some(attr_type.clone()));
                            functions.insert(attr_name.clone(), vec![getter]);
                        }
                        Funcs::Resource(functions) => {
                            let mut getter = match attr.modifier {
                                Some(weedle::interface::StringifierOrInheritOrStatic::Static(
                                    _,
                                )) => wit_encoder::ResourceFunc::static_(attr_name.clone(), false),
                                _ => wit_encoder::ResourceFunc::method(attr_name.clone(), false),
                            };
                            getter.set_result(Some(attr_type.clone()));
                            functions.insert(attr_name.clone(), vec![getter]);
                        }
                    }

                    if let Some(setter_name) = setter_name {
                        match &mut functions {
                            Funcs::Standalone(functions) => {
                                if is_static {
                                    unreachable!()
                                }
                                let mut setter =
                                    wit_encoder::StandaloneFunc::new(setter_name.clone(), false);
                                setter.set_params((attr_name, attr_type));
                                functions.insert(setter_name, vec![setter]);
                            }
                            Funcs::Resource(functions) => {
                                let mut setter = match attr.modifier {
                                    Some(
                                        weedle::interface::StringifierOrInheritOrStatic::Static(_),
                                    ) => wit_encoder::ResourceFunc::static_(
                                        setter_name.clone(),
                                        false,
                                    ),
                                    _ => wit_encoder::ResourceFunc::method(
                                        setter_name.clone(),
                                        false,
                                    ),
                                };
                                setter.set_params((attr_name, attr_type));
                                functions.insert(setter_name, vec![setter]);
                            }
                        }
                    }
                }
                weedle::interface::InterfaceMember::Constructor(constructor) => {
                    match &mut functions {
                        Funcs::Standalone(_) => {
                            bail!(
                                "Cannot create a singleton interface for {} with a constructor",
                                interface_name
                            );
                        }
                        Funcs::Resource(functions) => {
                            let mut function = wit_encoder::ResourceFunc::constructor();
                            let Some(args) = self.supported_args(
                                interface_name,
                                "constructor",
                                &constructor.args.body,
                            ) else {
                                continue;
                            };
                            function.set_params(self.function_args(args)?);
                            functions
                                .entry(Ident::new("constructor"))
                                .or_insert(vec![])
                                .push(function);
                        }
                    }
                }
                weedle::interface::InterfaceMember::Operation(operation) => {
                    if let Some(identifier) = operation.identifier {
                        if matches!(&operation.return_type, weedle::types::ReturnType::Type(ty) if self.references_skipped(ty))
                        {
                            handle_unsupported(
                                format!("{}.{}", interface_name, identifier.0),
                                "operation using a skipped type",
                                &self.unsupported_features,
                            );
                            continue;
                        }
                        let Some(args) =
                            self.supported_args(interface_name, identifier.0, &operation.args.body)
                        else {
                            continue;
                        };
                        let function_name = ident_name(identifier.0);
                        let mut async_ = false;

                        // extract type if returns a promise and mark as async
                        let return_type = match &operation.return_type {
                            weedle::types::ReturnType::Type(weedle::types::Type::Single(
                                weedle::types::SingleType::NonAny(
                                    weedle::types::NonAnyType::Promise(promise),
                                ),
                            )) => {
                                async_ = true;
                                &promise.generics.body
                            }
                            type_ => type_,
                        };

                        let results = match return_type {
                            weedle::types::ReturnType::Undefined(_) => None,
                            weedle::types::ReturnType::Type(type_) => {
                                Some(self.wi2w_type(type_, false)?.into())
                            }
                        };

                        let params = self.function_args(args)?;

                        // TODO: if operation.attributes includes `[Throws]`, make return a result.
                        match &mut functions {
                            Funcs::Standalone(functions) => {
                                let mut function = match operation.modifier {
                                    Some(weedle::interface::StringifierOrStatic::Static(_)) => {
                                        bail!(
                                            "Static functions unsupported for singleton interface {}",
                                            interface_name
                                        )
                                    }
                                    _ => wit_encoder::StandaloneFunc::new(
                                        function_name.clone(),
                                        async_,
                                    ),
                                };
                                function.set_params(params);
                                function.set_result(results);
                                functions
                                    .entry(function_name)
                                    .or_insert(vec![])
                                    .push(function);
                            }
                            Funcs::Resource(functions) => {
                                let mut function = match operation.modifier {
                                    Some(weedle::interface::StringifierOrStatic::Static(_)) => {
                                        wit_encoder::ResourceFunc::static_(
                                            function_name.clone(),
                                            async_,
                                        )
                                    }
                                    _ => wit_encoder::ResourceFunc::method(
                                        function_name.clone(),
                                        async_,
                                    ),
                                };
                                function.set_params(params);
                                function.set_result(results);
                                functions
                                    .entry(function_name)
                                    .or_insert(vec![])
                                    .push(function);
                            }
                        }
                    } else {
                        eprintln!(
                            "WARN: Skipping operation without identifier. Getter/setter/deleter not yet supported",
                        );
                        continue;
                    }
                }
            }
        }

        match functions {
            Funcs::Standalone(mut functions) => {
                for (func_name, functions) in &mut functions {
                    if functions.len() > 1 {
                        let variant_name = Ident::new(format!(
                            "{}-{}-params",
                            interface_name.raw_name(),
                            func_name.raw_name()
                        ));
                        let result = functions[0].result();
                        let same_results = functions.iter().all(|f| f.result() == result);
                        if !same_results {
                            handle_unsupported(
                                func_name,
                                "different results for overloading",
                                &self.unsupported_features,
                            );
                            functions.clear();
                            continue;
                        }
                        let optional = self
                            .interface_functions_params_to_variant(variant_name.clone(), functions);
                        functions.drain(1..);
                        let params = match optional {
                            true => {
                                wit_encoder::Type::option(wit_encoder::Type::named(variant_name))
                            }
                            false => wit_encoder::Type::named(variant_name),
                        };
                        functions[0].set_params(("params", params));
                    }
                }
                let items = functions
                    .into_iter()
                    .flat_map(|(_, functions)| functions.into_iter().map(InterfaceItem::Function));
                self.interface.items_mut().extend(items);
            }
            Funcs::Resource(mut functions) => {
                for (func_name, functions) in &mut functions {
                    if functions.len() > 1 {
                        let variant_name = Ident::new(format!(
                            "{}-{}-params",
                            interface_name.raw_name(),
                            func_name.raw_name()
                        ));
                        if let Some(results) = functions[0].result() {
                            let same_results = functions.iter().all(|f| match f.kind() {
                                wit_encoder::ResourceFuncKind::Method(_, _, r) => {
                                    r.as_ref().is_some_and(|v| v == results)
                                }
                                wit_encoder::ResourceFuncKind::Static(_, _, r) => {
                                    r.as_ref().is_some_and(|v| v == results)
                                }
                                wit_encoder::ResourceFuncKind::Constructor(_) => true,
                            });
                            if !same_results {
                                handle_unsupported(
                                    func_name,
                                    "different results for overloading",
                                    &self.unsupported_features,
                                );
                                functions.clear();
                                continue;
                            }
                        }
                        let optional = self
                            .resource_functions_params_to_variant(variant_name.clone(), functions);
                        functions.drain(1..);
                        let params = match optional {
                            true => {
                                wit_encoder::Type::option(wit_encoder::Type::named(variant_name))
                            }
                            false => wit_encoder::Type::named(variant_name),
                        };
                        functions[0].set_params(("params", params));
                    }
                }
                let resource = self
                    .interface
                    .items_mut()
                    .iter_mut()
                    .filter_map(|td| match td {
                        wit_encoder::InterfaceItem::TypeDef(td) => Some(td),
                        wit_encoder::InterfaceItem::Function(_) => None,
                    })
                    .find(|td| td.name() == interface_name);

                match resource {
                    None => {
                        self.waiting_resource_methods.insert(
                            interface_name.clone(),
                            functions.into_iter().flat_map(|(_, f)| f).collect(),
                        );
                    }
                    Some(resource) => {
                        let resource = match resource.kind_mut() {
                            wit_encoder::TypeDefKind::Resource(resource) => resource,
                            _ => panic!("Not a resource"),
                        };
                        resource.funcs_mut().extend(
                            functions
                                .into_iter()
                                .flat_map(|(_, functions)| functions.into_iter()),
                        );
                        if let Some(functions) =
                            self.waiting_resource_methods.remove(interface_name)
                        {
                            resource.funcs_mut().extend(functions);
                        }
                    }
                };
            }
        }

        Ok(())
    }

    fn params_to_tuple(&self, params: &mut wit_encoder::Params) -> (wit_encoder::Type, String) {
        if params.items().len() == 1 {
            if let Some((name, type_)) = params.items_mut().drain(..).next() {
                return (type_, name.to_string());
            }
        }

        let mut tuple = wit_encoder::Tuple::empty();
        let name = params
            .items()
            .iter()
            .map(|(name, _)| name.raw_name())
            .join("-");
        tuple
            .types_mut()
            .extend(params.items_mut().drain(..).map(|(_, type_)| type_));
        (wit_encoder::Type::Tuple(tuple), name)
    }

    fn resource_functions_params_to_variant(
        &mut self,
        variant_name: Ident,
        functions: &mut Vec<wit_encoder::ResourceFunc>,
    ) -> bool {
        let mut has_empty = false;
        if let Some(pos) = functions.iter().position(|f| f.params().items().is_empty()) {
            functions.remove(pos);
            has_empty = true;
        }
        let cases = functions
            .iter_mut()
            .map(|f| self.params_to_tuple(f.params_mut()))
            .map(|(tuple, name)| wit_encoder::VariantCase::value(name, tuple));

        let variant = wit_encoder::TypeDef::variant(variant_name, cases);
        self.interface.type_def(variant);
        has_empty
    }

    fn interface_functions_params_to_variant(
        &mut self,
        variant_name: Ident,
        functions: &mut Vec<StandaloneFunc>,
    ) -> bool {
        let mut has_empty = false;
        if let Some(pos) = functions.iter().position(|f| f.params().items().is_empty()) {
            functions.remove(pos);
            has_empty = true;
        }
        let cases = functions
            .iter_mut()
            .map(|f| self.params_to_tuple(f.params_mut()))
            .map(|(tuple, name)| wit_encoder::VariantCase::value(name, tuple));

        let variant = wit_encoder::TypeDef::variant(variant_name, cases);
        self.interface.type_def(variant);
        has_empty
    }

    fn resource_set_methods(
        &mut self,
        setlike: &weedle::interface::SetlikeInterfaceMember<'_>,
    ) -> anyhow::Result<LinkedHashMap<Ident, wit_encoder::ResourceFunc>> {
        let generic_type = self.wi2w_type(&setlike.generics.body.type_, false)?;
        assert!(
            setlike.readonly.is_some(),
            "TODO: add mutable setlike support"
        );
        let mut functions = LinkedHashMap::new();
        {
            let name = ident_name("has");
            functions.insert(name.clone(), {
                let mut func = wit_encoder::ResourceFunc::method(name, false);
                func.set_params(("value", generic_type.clone()));
                func.set_result(Some(wit_encoder::Type::Bool));
                func
            });
        }
        {
            let name = ident_name("values");
            let mut func = wit_encoder::ResourceFunc::method(name.clone(), false);
            func.set_result(Some(wit_encoder::Type::list(generic_type)));
            functions.insert(name, func);
        }
        Ok(functions)
    }
    fn interface_set_methods(
        &mut self,
        setlike: &weedle::interface::SetlikeInterfaceMember<'_>,
    ) -> anyhow::Result<LinkedHashMap<Ident, wit_encoder::StandaloneFunc>> {
        let generic_type = self.wi2w_type(&setlike.generics.body.type_, false)?;
        assert!(
            setlike.readonly.is_some(),
            "TODO: add mutable setlike support"
        );
        let mut functions = LinkedHashMap::new();
        {
            let name = ident_name("has");
            functions.insert(name.clone(), {
                let mut func = wit_encoder::StandaloneFunc::new(name, false);
                func.set_params(("value", generic_type.clone()));
                func.set_result(Some(wit_encoder::Type::Bool));
                func
            });
        }
        {
            let name = ident_name("values");
            let mut func = wit_encoder::StandaloneFunc::new(name.clone(), false);
            func.set_result(Some(wit_encoder::Type::list(generic_type)));
            functions.insert(name, func);
        }
        Ok(functions)
    }

    fn handle_resource_inheritance(&mut self) -> anyhow::Result<()> {
        let parents: HashSet<&Ident> = self.resource_inheritance_map.values().collect();
        let parents_funcs: HashMap<Ident, Vec<ResourceFunc>> = self
            .interface
            .items()
            .iter()
            .filter_map(|item| match item {
                InterfaceItem::Function(_) => None,
                InterfaceItem::TypeDef(type_def) => match type_def.kind() {
                    wit_encoder::TypeDefKind::Resource(resource) => {
                        if parents.contains(type_def.name()) {
                            Some((type_def.name().clone(), resource.funcs().to_vec()))
                        } else {
                            None
                        }
                    }
                    _ => None,
                },
            })
            .collect();

        let ancestors_map: BTreeMap<Ident, Vec<Ident>> =
            resolve_ancestors(&mut self.resource_inheritance_map);
        const CONSTRUCTOR_NAME: &str = "constructor";

        fn func_name(func: &ResourceFunc) -> &str {
            match func.kind() {
                wit_encoder::ResourceFuncKind::Method(name, _, _) => name.raw_name(),
                wit_encoder::ResourceFuncKind::Static(name, _, _) => name.raw_name(),
                wit_encoder::ResourceFuncKind::Constructor(_) => &CONSTRUCTOR_NAME,
            }
        }

        let unsupported_features = self.unsupported_features.clone();
        let resource_inheritance = self.resource_inheritance.clone();

        for (child, parents) in ancestors_map {
            let child_funcs = self
                .interface
                .items_mut()
                .into_iter()
                .find_map(|item| match item {
                    InterfaceItem::Function(_) => None,
                    InterfaceItem::TypeDef(type_def) => {
                        let name = type_def.name().clone();
                        match type_def.kind_mut() {
                            wit_encoder::TypeDefKind::Resource(resource) => {
                                if name == child {
                                    Some(resource.funcs_mut())
                                } else {
                                    None
                                }
                            }
                            _ => None,
                        }
                    }
                })
                .with_context(|| format!("Resource {child} not found"))?;
            let mut func_names: HashSet<String> = child_funcs
                .iter()
                .map(|f| func_name(f).to_string())
                .collect();
            for parent in &parents {
                let Some(parent_funcs) = parents_funcs.get(parent) else {
                    unknown_parent(&child, parent, &unsupported_features)?;
                    continue;
                };
                if matches!(
                    resource_inheritance,
                    ResourceInheritance::DuplicateMethods | ResourceInheritance::Both
                ) {
                    for parent_func in parent_funcs {
                        if !func_names.contains(func_name(parent_func)) {
                            func_names.insert(func_name(parent_func).to_string());
                            child_funcs.push(parent_func.clone());
                        }
                    }
                }
                if matches!(
                    resource_inheritance,
                    ResourceInheritance::AsMethods | ResourceInheritance::Both
                ) {
                    child_funcs.push({
                        let mut func = wit_encoder::ResourceFunc::method(
                            format!("as-{}", parent.raw_name()),
                            false,
                        );
                        func.set_result(Some(wit_encoder::Type::named(parent.clone())));
                        func
                    });
                }
            }

            if matches!(
                resource_inheritance,
                ResourceInheritance::AsMethods | ResourceInheritance::Both
            ) {
                for parent in parents {
                    let Some(parent_funcs) =
                        self.interface
                            .items_mut()
                            .into_iter()
                            .find_map(|item| match item {
                                InterfaceItem::Function(_) => None,
                                InterfaceItem::TypeDef(type_def) => {
                                    let name = type_def.name().clone();
                                    match type_def.kind_mut() {
                                        wit_encoder::TypeDefKind::Resource(resource) => {
                                            if name == parent {
                                                Some(resource.funcs_mut())
                                            } else {
                                                None
                                            }
                                        }
                                        _ => None,
                                    }
                                }
                            })
                    else {
                        // Already reported while merging the child's methods.
                        continue;
                    };
                    parent_funcs.push({
                        let mut func = wit_encoder::ResourceFunc::method(
                            format!("as-{}", child.raw_name()),
                            false,
                        );
                        func.set_result(Some(wit_encoder::Type::option(wit_encoder::Type::named(
                            child.clone(),
                        ))));
                        func
                    });
                }
            }
        }

        Ok(())
    }

    /// Returns the records that have an ancestor that isn't defined, so are missing its fields.
    fn handle_record_inheritance(&mut self) -> anyhow::Result<HashSet<Ident>> {
        let parents: HashSet<&Ident> = self.record_inheritance_map.values().collect();
        let parents_fields: HashMap<Ident, Vec<Field>> = self
            .interface
            .items()
            .iter()
            .filter_map(|item| match item {
                InterfaceItem::Function(_) => None,
                InterfaceItem::TypeDef(type_def) => match type_def.kind() {
                    wit_encoder::TypeDefKind::Record(record) => {
                        if parents.contains(type_def.name()) {
                            Some((type_def.name().clone(), record.fields().to_vec()))
                        } else {
                            None
                        }
                    }
                    _ => None,
                },
            })
            .collect();

        let ancestors_map: BTreeMap<Ident, Vec<Ident>> =
            resolve_ancestors(&mut self.record_inheritance_map);

        let unsupported_features = self.unsupported_features.clone();
        let mut records_missing_parent = HashSet::new();

        for (child, parents) in ancestors_map {
            let child_fields = self
                .interface
                .items_mut()
                .into_iter()
                .find_map(|item| match item {
                    InterfaceItem::Function(_) => None,
                    InterfaceItem::TypeDef(type_def) => {
                        let name = type_def.name().clone();
                        match type_def.kind_mut() {
                            wit_encoder::TypeDefKind::Record(record) => {
                                if name == child {
                                    Some(record.fields_mut())
                                } else {
                                    None
                                }
                            }
                            _ => None,
                        }
                    }
                })
                .with_context(|| format!("Record {child} not found"))?;
            let mut field_names: HashSet<Ident> =
                child_fields.iter().map(|f| f.name().clone()).collect();
            for parent in &parents {
                let Some(parent_fields) = parents_fields.get(parent) else {
                    unknown_parent(&child, parent, &unsupported_features)?;
                    records_missing_parent.insert(child.clone());
                    continue;
                };
                for parent_field in parent_fields {
                    if !field_names.contains(parent_field.name()) {
                        field_names.insert(parent_field.name().clone());
                        child_fields.push(parent_field.clone());
                    }
                }
            }
        }

        Ok(records_missing_parent)
    }

    // > Empty types, such as records with no fields, are not permitted, to avoid complications in source languages.
    // https://github.com/WebAssembly/component-model/blob/main/design/mvp/CanonicalABI.md#element-size
    fn fill_empty_records(&mut self, records_missing_parent: &HashSet<Ident>) {
        for item in self.interface.items_mut() {
            let InterfaceItem::TypeDef(type_def) = item else {
                continue;
            };
            let description = match records_missing_parent.contains(type_def.name()) {
                true => EMPTY_RECORD_UNKNOWN_PARENT_DOCS,
                false => EMPTY_RECORD_DOCS,
            };
            let wit_encoder::TypeDefKind::Record(record) = type_def.kind_mut() else {
                continue;
            };
            if record.fields().is_empty() {
                record
                    .fields_mut()
                    .push((EMPTY_RECORD_FIELD_NAME, wit_encoder::Type::Bool).into());
                type_def.set_docs(Some(format!("{description}\n{EMPTY_RECORD_SPEC}")));
            }
        }
    }
}

pub(super) fn ident_name(src: &str) -> wit_encoder::Ident {
    // doing to_pascal_case first to get rid of all dashes. E.g. "A-1" should turn into "a1" and not "a-1".
    let mut name = src.to_pascal_case().to_kebab_case();
    if matches!(name.chars().next(), Some(c) if c.is_ascii_digit()) {
        name = format!("x{name}");
    }
    wit_encoder::Ident::new(name)
}

fn namespace_to_interface_member(
    mixin_member: weedle::namespace::NamespaceMember,
) -> weedle::interface::InterfaceMember {
    match mixin_member {
        weedle::namespace::NamespaceMember::Const(const_) => {
            weedle::interface::InterfaceMember::Const(weedle::interface::ConstMember {
                attributes: const_.attributes,
                const_: const_.const_,
                const_type: const_.const_type,
                identifier: const_.identifier,
                assign: weedle::term::Assign,
                const_value: const_.const_value,
                semi_colon: weedle::term::SemiColon,
            })
        }
        weedle::namespace::NamespaceMember::Operation(operation) => {
            weedle::interface::InterfaceMember::Operation(
                weedle::interface::OperationInterfaceMember {
                    attributes: operation.attributes,
                    modifier: None,
                    special: None,
                    return_type: operation.return_type,
                    identifier: operation.identifier,
                    args: operation.args,
                    semi_colon: operation.semi_colon,
                },
            )
        }
        weedle::namespace::NamespaceMember::Attribute(attribute) => {
            weedle::interface::InterfaceMember::Attribute(
                weedle::interface::AttributeInterfaceMember {
                    attributes: attribute.attributes,
                    modifier: None,
                    readonly: Some(weedle::term::ReadOnly),
                    attribute: attribute.attribute,
                    type_: attribute.type_,
                    identifier: attribute.identifier,
                    semi_colon: attribute.semi_colon,
                },
            )
        }
    }
}

fn mixin_to_interface_member(
    mixin_member: weedle::mixin::MixinMember,
) -> weedle::interface::InterfaceMember {
    match mixin_member {
        weedle::mixin::MixinMember::Const(const_) => {
            weedle::interface::InterfaceMember::Const(const_)
        }
        weedle::mixin::MixinMember::Operation(operation) => {
            weedle::interface::InterfaceMember::Operation(
                weedle::interface::OperationInterfaceMember {
                    attributes: operation.attributes,
                    modifier: operation.stringifier.map(|stringifier| {
                        weedle::interface::StringifierOrStatic::Stringifier(stringifier)
                    }),
                    special: None,
                    return_type: operation.return_type,
                    identifier: operation.identifier,
                    args: operation.args,
                    semi_colon: operation.semi_colon,
                },
            )
        }
        weedle::mixin::MixinMember::Attribute(attribute) => {
            weedle::interface::InterfaceMember::Attribute(
                weedle::interface::AttributeInterfaceMember {
                    attributes: attribute.attributes,
                    modifier: attribute.stringifier.map(|stringifier| {
                        weedle::interface::StringifierOrInheritOrStatic::Stringifier(stringifier)
                    }),
                    readonly: attribute.readonly,
                    attribute: attribute.attribute,
                    type_: attribute.type_,
                    identifier: attribute.identifier,
                    semi_colon: attribute.semi_colon,
                },
            )
        }
        weedle::mixin::MixinMember::Stringifier(stringifier) => {
            weedle::interface::InterfaceMember::Stringifier(stringifier)
        }
    }
}

fn resolve_ancestors(input: &BTreeMap<Ident, Ident>) -> BTreeMap<Ident, Vec<Ident>> {
    // TODO: memoize the work
    let mut output: BTreeMap<Ident, Vec<Ident>> = BTreeMap::new();

    for child in input.keys() {
        let mut ancestry: Vec<Ident> = Vec::new();
        let mut current = child;

        while let Some(parent) = input.get(current) {
            ancestry.push(parent.clone());
            current = parent;
        }

        output.insert(child.clone(), ancestry);
    }

    output
}
