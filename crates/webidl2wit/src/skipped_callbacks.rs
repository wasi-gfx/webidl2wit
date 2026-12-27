//! Resolve callback dependencies before lowering: declarations need not precede their uses.
use std::collections::{HashMap, HashSet};

use weedle::{
    types::{NonAnyType, ReturnType, SingleType, Type, UnionMemberType},
    Definition,
};

pub(super) fn skipped_definitions<'a>(input: &[Definition<'a>]) -> HashSet<&'a str> {
    let mut skipped = HashSet::new();
    for item in input {
        match item {
            Definition::Callback(c) => {
                skipped.insert(c.identifier.0);
            }
            Definition::CallbackInterface(c) => {
                skipped.insert(c.identifier.0);
            }
            _ => {}
        }
    }
    if skipped.is_empty() {
        return skipped;
    }

    // Follow reverse edges so even a chain in reverse order takes one visit per edge.
    let mut aliases = HashMap::<_, Vec<_>>::new();
    for item in input {
        if let Definition::Typedef(alias) = item {
            visit_names(&alias.type_.type_, &mut |name| {
                aliases.entry(name).or_default().push(alias.identifier.0);
            });
        }
    }
    let mut pending = skipped.iter().copied().collect::<Vec<_>>();
    while let Some(name) = pending.pop() {
        if let Some(users) = aliases.remove(name) {
            pending.extend(users.into_iter().filter(|alias| skipped.insert(*alias)));
        }
    }
    skipped
}

pub(super) fn references_skipped(ty: &Type, skipped: &HashSet<&str>) -> bool {
    let mut found = false;
    if !skipped.is_empty() {
        visit_names(ty, &mut |name| found |= skipped.contains(name));
    }
    found
}

fn visit_names<'a>(ty: &Type<'a>, visit: &mut impl FnMut(&'a str)) {
    fn non_any<'a>(ty: &NonAnyType<'a>, visit: &mut impl FnMut(&'a str)) {
        match ty {
            NonAnyType::Identifier(id) => visit(id.type_.0),
            NonAnyType::Promise(p) => {
                if let ReturnType::Type(ty) = &*p.generics.body {
                    visit_names(ty, visit);
                }
            }
            NonAnyType::Sequence(s) => visit_names(&s.type_.generics.body, visit),
            NonAnyType::FrozenArrayType(a) => visit_names(&a.type_.generics.body, visit),
            NonAnyType::ObservableArrayType(a) => visit_names(&a.type_.generics.body, visit),
            NonAnyType::RecordType(r) => visit_names(&r.type_.generics.body.2, visit),
            _ => {}
        }
    }
    fn union<'a>(members: &[UnionMemberType<'a>], visit: &mut impl FnMut(&'a str)) {
        for member in members {
            match member {
                UnionMemberType::Single(single) => non_any(&single.type_, visit),
                UnionMemberType::Union(nested) => union(&nested.type_.body.list, visit),
            }
        }
    }
    match ty {
        Type::Single(SingleType::Any(_)) => {}
        Type::Single(SingleType::NonAny(ty)) => non_any(ty, visit),
        Type::Union(u) => union(&u.type_.body.list, visit),
    }
}
