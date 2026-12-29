use std::collections::{BTreeMap, HashSet};

use anyhow::{bail, ensure, Result};
use wit_encoder::{Interface, InterfaceItem, ResourceFuncKind, Type, TypeDefKind};

/// Explicit host policy, using generated WIT names (without `%` escapes).
/// Error types must be enums declared in the input. WebIDL cannot describe
/// which exceptions a host maps to each case.
#[derive(Clone, Copy, Debug)]
#[non_exhaustive]
pub enum ErrorMapping<'a> {
    /// Wrap one promise operation in a result. Use `None` for a singleton.
    /// Select the declaring resource, before inherited methods are duplicated.
    Promise {
        resource: Option<&'a str>,
        operation: &'a str,
        error: &'a str,
    },
}

pub(super) fn apply(interface: &mut Interface, mappings: &[ErrorMapping<'_>]) -> Result<()> {
    if mappings.is_empty() {
        return Ok(());
    }

    let enums: HashSet<_> = interface
        .items()
        .iter()
        .filter_map(|item| match item {
            InterfaceItem::TypeDef(def) if matches!(def.kind(), TypeDefKind::Enum(_)) => {
                Some(def.name().raw_name())
            }
            _ => None,
        })
        .collect();
    let mut pending = BTreeMap::new();
    let mut matched = vec![false; mappings.len()];
    for (index, &mapping) in mappings.iter().enumerate() {
        let ErrorMapping::Promise {
            resource,
            operation,
            error,
        } = mapping;
        ensure!(
            enums.contains(error),
            "expected an error enum named {error}"
        );
        ensure!(
            pending
                .insert((resource, operation), (index, error))
                .is_none(),
            "duplicate error mapping for {mapping:?}"
        );
    }

    // Work on the resolved overload names. Keep the existing borrowing pass
    // responsible for nested resources on either side of the call.
    let mut rejection = |resource: Option<&str>, operation: &str| -> Result<Option<Type>> {
        let Some(&(index, name)) = pending.get(&(resource, operation)) else {
            return Ok(None);
        };
        ensure!(!matched[index], "ambiguous promise operation {operation}");
        matched[index] = true;
        Ok(Some(Type::named(name.to_owned())))
    };
    for item in interface.items_mut() {
        match item {
            InterfaceItem::Function(func) if func.async_() => {
                if let Some(error) = rejection(None, func.name().raw_name())? {
                    wrap(func.result_mut(), error);
                }
            }
            InterfaceItem::TypeDef(def) => {
                let name = def.name().clone();
                if let TypeDefKind::Resource(resource) = def.kind_mut() {
                    for func in resource.funcs_mut() {
                        let operation = match func.kind() {
                            ResourceFuncKind::Method(op, true, _)
                            | ResourceFuncKind::Static(op, true, _) => op,
                            _ => continue,
                        };
                        if let Some(error) = rejection(Some(name.raw_name()), operation.raw_name())?
                        {
                            wrap(func.result_mut(), error);
                        }
                    }
                }
            }
            _ => {}
        }
    }
    for (key, (index, _)) in pending {
        if !matched[index] {
            bail!("no promise operation for error mapping {key:?}");
        }
    }
    Ok(())
}

fn wrap(result: &mut Option<Type>, error: Type) {
    *result = Some(match result.take() {
        Some(ok) => Type::result_both(ok, error),
        None => Type::result_err(error),
    });
}
