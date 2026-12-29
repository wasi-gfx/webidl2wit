use std::collections::BTreeMap;

use itertools::Itertools;
use wit_encoder::Ident;

use crate::{
    custom_resources::TypedArrayKind,
    translations::{ident_name, State},
};

impl State<'_> {
    // WebIdl 2 Wit
    pub fn wi2w_type(
        &mut self,
        wi: &weedle::types::Type,
        mut optional: bool,
    ) -> anyhow::Result<wit_encoder::Type> {
        match wi {
            weedle::types::Type::Single(weedle::types::SingleType::NonAny(type_)) => {
                self.wi_non_any2w(type_, optional)
            }
            weedle::types::Type::Single(weedle::types::SingleType::Any(_any)) => {
                Ok(wit_encoder::Type::named(self.found_any()))
            }
            weedle::types::Type::Union(union) => {
                optional = optional || union.q_mark.is_some();

                // Use a sorted map to deduplicate types that are different in WebIDL but are the same in wit.
                // e.g. `(long or DOMString or ByteString)` should not have two sting options.

                let mut cases = BTreeMap::new();
                for member in &union.type_.body.list {
                    let weedle::types::UnionMemberType::Single(member) = member else {
                        anyhow::bail!("nested unions are not supported");
                    };
                    if matches!(member.type_, weedle::types::NonAnyType::Undefined(_)) {
                        optional = true;
                        continue;
                    }
                    let ty = self.wi_non_any2w(&member.type_, false)?;
                    let name = clean_generic(ty.to_string());
                    if name == "null" {
                        optional = true;
                    } else {
                        cases.insert(name, ty);
                    }
                }

                // Only create `Variant` if there's more than one type.
                if cases.len() == 1 {
                    let (_, type_) = cases.into_iter().next().unwrap();
                    return Ok(match optional {
                        true => ensure_optional(type_),
                        false => type_,
                    });
                }

                let variant_name = cases
                    .keys()
                    .map(|name| name.to_owned())
                    .collect_vec()
                    .join("-or-");
                let variant_name = ident_name(&variant_name);

                if self.interface.items().iter().all(|dt| match dt {
                    wit_encoder::InterfaceItem::TypeDef(dt) => dt.name() != &variant_name,
                    wit_encoder::InterfaceItem::Function(_) => true,
                }) {
                    self.interface.type_def({
                        let cases = cases
                            .into_iter()
                            .map(|(name, case)| wit_encoder::VariantCase::value(name, case))
                            .collect_vec();

                        wit_encoder::TypeDef::variant(variant_name.clone(), cases)
                    });
                }

                Ok(match optional {
                    true => ensure_optional(wit_encoder::Type::named(variant_name)),
                    false => wit_encoder::Type::named(variant_name),
                })
            }
        }
    }

    pub(super) fn wi2w_return_type(
        &mut self,
        ty: &weedle::types::Type,
    ) -> anyhow::Result<Option<wit_encoder::Type>> {
        use weedle::types::{NonAnyType, SingleType, Type};
        match ty {
            Type::Single(SingleType::NonAny(NonAnyType::Undefined(_))) => Ok(None),
            _ => self.wi2w_type(ty, false).map(Some),
        }
    }

    // WebIdl non any 2 Wit
    fn wi_non_any2w(
        &mut self,
        wi: &weedle::types::NonAnyType,
        optional: bool,
    ) -> anyhow::Result<wit_encoder::Type> {
        let (type_, q_mark) = match wi {
            weedle::types::NonAnyType::Undefined(_) => anyhow::bail!("undefined has no WIT value"),
            weedle::types::NonAnyType::Bigint(_) => {
                anyhow::bail!("bigint has no lossless WIT integer type")
            }
            weedle::types::NonAnyType::AsyncSequence(_) => {
                anyhow::bail!("async_sequence is not supported")
            }
            weedle::types::NonAnyType::Boolean(b) => (wit_encoder::Type::Bool, b.q_mark),
            weedle::types::NonAnyType::ByteString(s) => (wit_encoder::Type::String, s.q_mark),
            weedle::types::NonAnyType::DOMString(s) => (wit_encoder::Type::String, s.q_mark),
            weedle::types::NonAnyType::USVString(s) => (wit_encoder::Type::String, s.q_mark),
            weedle::types::NonAnyType::Integer(int) => (
                match int.type_ {
                    weedle::types::IntegerType::LongLong(int) => match int.unsigned {
                        Some(_) => wit_encoder::Type::U64,
                        None => wit_encoder::Type::S64,
                    },
                    weedle::types::IntegerType::Long(int) => match int.unsigned {
                        Some(_) => wit_encoder::Type::U32,
                        None => wit_encoder::Type::S32,
                    },
                    weedle::types::IntegerType::Short(int) => match int.unsigned {
                        Some(_) => wit_encoder::Type::U16,
                        None => wit_encoder::Type::S16,
                    },
                },
                int.q_mark,
            ),
            weedle::types::NonAnyType::FloatingPoint(float) => (
                match float.type_ {
                    weedle::types::FloatingPointType::Float(_) => wit_encoder::Type::F32,
                    weedle::types::FloatingPointType::Double(_) => wit_encoder::Type::F64,
                },
                float.q_mark,
            ),
            weedle::types::NonAnyType::Identifier(ident) => {
                // TODO: can remove this check one weedle has native support for AllowSharedBufferSource
                if ident.type_.0 == "AllowSharedBufferSource" {
                    self.add_allow_shared_buffer_source()?;
                }
                let mut type_ = wit_encoder::Type::named(ident_name(ident.type_.0));
                if ident.q_mark.is_some() {
                    type_ = ensure_optional(type_)
                }
                (type_, ident.q_mark)
            }
            weedle::types::NonAnyType::Promise(promise) => (
                wit_encoder::Type::future(self.wi2w_return_type(&promise.generics.body)?),
                // Promise doesn't have q_mark. I.e. is not `MayBeNull`
                None,
            ),
            weedle::types::NonAnyType::Sequence(seq) => {
                let type_ = self.wi2w_type(&seq.type_.generics.body.type_, false)?;
                (wit_encoder::Type::list(type_), seq.q_mark)
            }
            weedle::types::NonAnyType::Error(_) => todo!(),
            weedle::types::NonAnyType::Byte(b) => (wit_encoder::Type::S8, b.q_mark),
            weedle::types::NonAnyType::Octet(o) => (wit_encoder::Type::U8, o.q_mark),
            weedle::types::NonAnyType::Object(o) => {
                let object = self.add_object();
                (wit_encoder::Type::named(object), o.q_mark)
            }
            weedle::types::NonAnyType::Symbol(_) => todo!(),
            weedle::types::NonAnyType::ArrayBuffer(a) => {
                let buffer = self.add_array_buffer()?;
                (wit_encoder::Type::named(buffer), a.q_mark)
            }
            weedle::types::NonAnyType::DataView(d) => {
                let view = self.add_data_view()?;
                (wit_encoder::Type::named(view), d.q_mark)
            }
            weedle::types::NonAnyType::Int8Array(a) => {
                let array = self.add_typed_array(TypedArrayKind::Int8)?;
                (wit_encoder::Type::named(array), a.q_mark)
            }
            weedle::types::NonAnyType::Int16Array(a) => {
                let array = self.add_typed_array(TypedArrayKind::Int16)?;
                (wit_encoder::Type::named(array), a.q_mark)
            }
            weedle::types::NonAnyType::Int32Array(a) => {
                let array = self.add_typed_array(TypedArrayKind::Int32)?;
                (wit_encoder::Type::named(array), a.q_mark)
            }
            weedle::types::NonAnyType::Uint8Array(a) => {
                let array = self.add_typed_array(TypedArrayKind::UInt8)?;
                (wit_encoder::Type::named(array), a.q_mark)
            }
            weedle::types::NonAnyType::Uint16Array(a) => {
                let array = self.add_typed_array(TypedArrayKind::UInt16)?;
                (wit_encoder::Type::named(array), a.q_mark)
            }
            weedle::types::NonAnyType::Uint32Array(a) => {
                let array = self.add_typed_array(TypedArrayKind::UInt32)?;
                (wit_encoder::Type::named(array), a.q_mark)
            }
            weedle::types::NonAnyType::Uint8ClampedArray(a) => {
                let array = self.add_typed_array(TypedArrayKind::UInt8Clamped)?;
                (wit_encoder::Type::named(array), a.q_mark)
            }
            weedle::types::NonAnyType::Float32Array(a) => {
                let array = self.add_typed_array(TypedArrayKind::Float32)?;
                (wit_encoder::Type::named(array), a.q_mark)
            }
            weedle::types::NonAnyType::Float64Array(a) => {
                let array = self.add_typed_array(TypedArrayKind::Float64)?;
                (wit_encoder::Type::named(array), a.q_mark)
            }
            weedle::types::NonAnyType::ArrayBufferView(a) => {
                let buffer_view = self.add_array_buffer_view()?;
                (wit_encoder::Type::named(buffer_view), a.q_mark)
            }
            weedle::types::NonAnyType::BufferSource(b) => {
                let buffer_source = self.add_buffer_source()?;
                (wit_encoder::Type::named(buffer_source), b.q_mark)
            }
            weedle::types::NonAnyType::FrozenArrayType(a) => {
                let type_ = self.wi2w_type(&a.type_.generics.body.type_, false)?;
                (wit_encoder::Type::list(type_), a.q_mark)
            }
            weedle::types::NonAnyType::RecordType(r) => {
                let record = self.add_record(&r.type_)?;
                (wit_encoder::Type::named(record), r.q_mark)
            }
            weedle::types::NonAnyType::ObservableArrayType(a) => {
                let type_ = self.wi2w_type(&a.type_.generics.body.type_, false)?;
                (wit_encoder::Type::list(type_), a.q_mark)
            }
        };

        Ok(match optional || q_mark.is_some() {
            false => type_,
            true => ensure_optional(type_),
        })
    }

    pub(super) fn found_any(&mut self) -> wit_encoder::Ident {
        let any_name = Ident::new("any");

        if !self.any_found {
            // TODO: this should run after all types (except variants) are added, and should have a case for each type.
            let any = wit_encoder::TypeDef::variant(
                any_name.clone(),
                [
                    wit_encoder::VariantCase::value("bool", wit_encoder::Type::Bool),
                    wit_encoder::VariantCase::value("s8", wit_encoder::Type::S8),
                    wit_encoder::VariantCase::value("s16", wit_encoder::Type::S16),
                    wit_encoder::VariantCase::value("s32", wit_encoder::Type::S32),
                    wit_encoder::VariantCase::value("s64", wit_encoder::Type::S64),
                    wit_encoder::VariantCase::value("u8", wit_encoder::Type::U8),
                    wit_encoder::VariantCase::value("u16", wit_encoder::Type::U16),
                    wit_encoder::VariantCase::value("u32", wit_encoder::Type::U32),
                    wit_encoder::VariantCase::value("u64", wit_encoder::Type::U64),
                    wit_encoder::VariantCase::value("f32", wit_encoder::Type::F32),
                    wit_encoder::VariantCase::value("f64", wit_encoder::Type::F64),
                    wit_encoder::VariantCase::value("string", wit_encoder::Type::String),
                ],
            );
            self.interface
                .items_mut()
                .push(wit_encoder::InterfaceItem::TypeDef(any));
            self.any_found = true;
        }

        any_name
    }
}

// there are multiple levels where an item can be made optional. This will wrap the type in Type::Option unless its already Type::Option.
fn ensure_optional(type_: wit_encoder::Type) -> wit_encoder::Type {
    match type_ {
        wit_encoder::Type::Option(_) => type_,
        _ => wit_encoder::Type::option(type_),
    }
}

pub(crate) fn clean_generic(mut s: String) -> String {
    if s.contains("<") {
        s = s.replace("<", "-");
        s = s.replace(">", "")
    }
    s
}
